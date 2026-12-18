#!/usr/bin/env Rscript
# bartMachine MCP server: exposes fitting, prediction, intervals, importance, diagnostics and partial dependence as tools of the
# Model Context Protocol, so agents that don't write R can use bartMachine. Transport: stdio (one JSON-RPC message per line).
# Needs R, bartMachine (>= 2.1.0) and jsonlite. See mcp/README.md for the client configuration.
#
#   Rscript mcp/bartmachine_mcp.R            serve on stdin / stdout
#   BARTMACHINE_MCP_THREADS=4                threads for the engine (default: 2)
#
# Models live in this process, under ids that fit_model returns, until the server stops; save_model / load_model keep them.
# Data come inline (an array of row objects or an object of columns) or from a CSV file. Nothing but protocol messages is ever
# written to stdout: the package's own output goes to stderr.

suppressPackageStartupMessages({
  library(jsonlite)
  invisible(utils::capture.output(library(bartMachine)))
})
SERVER_VERSION <- "0.1.0"
threads <- suppressWarnings(as.integer(Sys.getenv("BARTMACHINE_MCP_THREADS", "2")))
invisible(utils::capture.output(set_bart_machine_num_cores(if (is.na(threads) || threads < 1) 2L else threads)))
models <- new.env()
next_id <- 0L

log_err <- function(...) cat(..., "\n", sep = "", file = stderr())

# Runs code with everything it prints sent to stderr; returns its value.
quietly <- function(expr) {
  value <- NULL
  out <- utils::capture.output(value <- withCallingHandlers(expr, warning = function(w) {
    log_err("warning: ", conditionMessage(w)); invokeRestart("muffleWarning")
  }))
  if (length(out)) log_err(paste(out, collapse = "\n"))
  value
}

# ---------------------------------------------------------------- data
as_frame <- function(data, path) {
  if (!is.null(path)) {
    if (!file.exists(path)) stop("data_csv_path: no file at ", path)
    df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else if (!is.null(data)) {
    df <- jsonlite::fromJSON(jsonlite::toJSON(data, auto_unbox = TRUE, null = "null", na = "null"))
    df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  } else stop("give the data, either inline as \"data\" or as a file in \"data_csv_path\"")
  if (!nrow(df)) stop("the data have no rows")
  for (j in names(df)) if (is.character(df[[j]]) || is.logical(df[[j]])) df[[j]] <- factor(df[[j]])
  df
}

get_model <- function(id) {
  if (is.null(id) || !exists(id, envir = models, inherits = FALSE)) {
    stop("unknown model_id \"", id, "\"; list_models shows the models of this session")
  }
  get(id, envir = models)
}

predictors_of <- function(fit, df) {
  names_needed <- colnames(fit$X)
  missing <- setdiff(names_needed, names(df))
  if (length(missing)) stop("the data lack the predictor column(s) ", paste(missing, collapse = ", "), " that the model was fit with")
  df[, names_needed, drop = FALSE]
}

model_summary <- function(id, fit) {
  s <- list(model_id = id, task = fit$pred_type, n = fit$n, num_predictors = ncol(fit$X), predictors = colnames(fit$X),
            num_trees = fit$num_trees, num_burn_in = fit$num_burn_in, num_samples = fit$num_iterations_after_burn_in,
            num_chains = fit$num_chains)
  if (fit$pred_type == "regression") {
    s$training_rmse <- fit$rmse_train
    s$training_pseudo_r2 <- fit$PseudoRsq
    s$sigma_estimate <- sqrt(mean(quietly(get_sigsqs(fit, verbose = FALSE))))
  } else if (fit$pred_type == "multiclass") {
    s$classes <- fit$y_levels
    s$multiclass_method <- fit$multiclass_method
    s$training_misclassification <- fit$misclassification_error
  } else {
    s$target_level <- fit$y_levels[1]
    s$training_misclassification <- fit$misclassification_error
  }
  s
}

# ---------------------------------------------------------------- tools
data_props <- list(
  data = list(description = "The data inline: an array of row objects ([{\"x1\": 1, \"y\": 2}, ...]) or an object of columns ({\"x1\": [...], ...}). Missing values as null.",
              type = c("array", "object")),
  data_csv_path = list(type = "string", description = "Instead of data: the path of a CSV file with a header row.")
)
model_id_prop <- list(model_id = list(type = "string", description = "An id returned by fit_model or load_model."))

TOOLS <- list(
  fit_model = list(
    description = "Fit a BART model (bartMachine) for regression or classification. Returns a model_id for the other tools and a summary (training fit, sigma). Character or boolean columns become factors; a factor response with two levels gives a classification model, with more levels a multiclass model (see multiclass_method). Missing predictor values are handled without imputation when use_missing_data is true.",
    inputSchema = list(type = "object", required = list("response"), properties = c(data_props, list(
      response = list(type = "string", description = "Name of the response column."),
      predictors = list(type = "array", items = list(type = "string"), description = "Predictor columns (default: every other column)."),
      task = list(type = "string", enum = list("auto", "regression", "classification"), description = "Default auto: classification if the response is text, boolean or has two numeric values 0/1."),
      num_trees = list(type = "integer", description = "Default 50."),
      num_burn_in = list(type = "integer", description = "Default 250."),
      num_samples = list(type = "integer", description = "Posterior samples kept after burn-in. Default 1000."),
      num_chains = list(type = "integer", description = "Default 1. Use 4 to check convergence with convergence_diagnostics."),
      seed = list(type = "integer", description = "Default 1; results are reproducible for a given seed."),
      use_missing_data = list(type = "boolean", description = "Handle missing predictor values in the trees (default false: rows with missing predictors are an error)."),
      missing_indicators = list(type = "boolean", description = "Also add indicators of missingness as predictors (with use_missing_data)."),
      k = list(type = "number", description = "Prior shrinkage of the leaf values (default 2)."),
      multiclass_method = list(type = "string", enum = list("sequential", "probit_independent", "probit"), description = "More than two classes only: sequential binary models, multinomial probit with independent utilities (default), or with correlated utilities."),
      tune = list(type = "boolean", description = "Choose k, nu/q and the number of trees by cross-validation (bartMachineCV); slower.")
    ))),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      if (is.null(a$response) || !a$response %in% names(df)) stop("response: no column named \"", a$response, "\"")
      y <- df[[a$response]]
      preds <- if (length(a$predictors)) unlist(a$predictors) else setdiff(names(df), a$response)
      bad <- setdiff(preds, names(df)); if (length(bad)) stop("predictors: no column(s) ", paste(bad, collapse = ", "))
      X <- df[, preds, drop = FALSE]
      task <- if (is.null(a$task)) "auto" else a$task
      if (task == "auto") task <- if (is.factor(y) || (is.numeric(y) && all(stats::na.omit(y) %in% c(0, 1)))) "classification" else "regression"
      if (task == "classification") {
        y <- factor(y)
        if (nlevels(y) < 2) stop("classification needs a response with at least two values; this one has ", nlevels(y))
      } else if (!is.numeric(y)) stop("regression needs a numeric response; \"", a$response, "\" is not")
      if (anyNA(y)) stop("the response has missing values: drop those rows first")
      args <- list(X = X, y = y, seed = if (is.null(a$seed)) 1L else as.integer(a$seed), verbose = FALSE)
      for (opt in c("num_trees", "num_burn_in", "num_samples", "num_chains", "use_missing_data", "missing_indicators", "k", "multiclass_method")) {
        if (!is.null(a[[opt]])) args[[opt]] <- a[[opt]]
      }
      if (isTRUE(a$tune) && is.factor(y) && nlevels(y) > 2) stop("tune is not available for more than two classes")
      if (isTRUE(a$tune)) {
        if (!is.null(args$num_trees)) { args$num_trees_cvs <- args$num_trees; args$num_trees <- NULL }
        args$k <- NULL
        fit <- quietly(do.call(bartMachineCV, args))
      } else fit <- quietly(do.call(bartMachine, args))
      next_id <<- next_id + 1L
      id <- paste0("m", next_id)
      assign(id, fit, envir = models)
      model_summary(id, fit)
    }),

  predict = list(
    description = "Predict with a fitted model, optionally with credible intervals (for the mean f(x)) or prediction intervals (for a new observation). For classification returns the probability of the target level, or the class; for more than two classes one probability column per class, or the class.",
    inputSchema = list(type = "object", required = list("model_id"), properties = c(model_id_prop, data_props, list(
      intervals = list(type = "string", enum = list("none", "credible", "prediction"), description = "Regression only. Default none."),
      conf_level = list(type = "number", description = "Interval level, default 0.95."),
      type = list(type = "string", enum = list("prob", "class"), description = "Classification only. Default prob."),
      output_csv_path = list(type = "string", description = "Write the predictions to this CSV file instead of returning them (for large data).")
    ))),
    run = function(a) {
      fit <- get_model(a$model_id)
      X <- predictors_of(fit, as_frame(a$data, a$data_csv_path))
      level <- if (is.null(a$conf_level)) 0.95 else a$conf_level
      if (fit$pred_type == "multiclass") {
        type <- if (is.null(a$type)) "prob" else a$type
        p <- quietly(predict(fit, X, type = type))
        out <- if (type == "prob") as.data.frame(p) else data.frame(prediction = p)
        note <- if (type == "prob") "probability of each class (one column per class)" else "predicted class (the most probable)"
      } else if (fit$pred_type == "classification") {
        type <- if (is.null(a$type)) "prob" else a$type
        out <- data.frame(prediction = quietly(predict(fit, X, type = type)))
        note <- if (type == "prob") paste0("probability of \"", fit$y_levels[1], "\"") else "predicted class"
      } else {
        out <- data.frame(prediction = quietly(predict(fit, X)))
        intervals <- if (is.null(a$intervals)) "none" else a$intervals
        if (intervals == "credible") out <- cbind(out, quietly(calc_credible_intervals(fit, X, conf_level = level)))
        if (intervals == "prediction") out <- cbind(out, quietly(calc_prediction_intervals(fit, X, conf_level = level)))
        note <- "posterior mean of f(x)"
      }
      if (!is.null(a$output_csv_path)) {
        utils::write.csv(out, a$output_csv_path, row.names = FALSE)
        return(list(rows = nrow(out), columns = names(out), written_to = a$output_csv_path, prediction_is = note))
      }
      list(prediction_is = note, predictions = out)
    }),

  variable_importance = list(
    description = "How often each predictor is used in the trees (inclusion proportions, averaged over several short refits), highest first.",
    inputSchema = list(type = "object", required = list("model_id"), properties = c(model_id_prop, list(
      num_replicates = list(type = "integer", description = "Default 5.")))),
    run = function(a) {
      fit <- get_model(a$model_id)
      imp <- quietly(investigate_var_importance(fit, num_replicates = if (is.null(a$num_replicates)) 5L else a$num_replicates,
                                                plot = FALSE, verbose = FALSE))
      o <- order(-imp$avg_var_props)
      list(importance = data.frame(predictor = names(imp$avg_var_props)[o], inclusion_proportion = unname(imp$avg_var_props[o]),
                                   sd = unname(imp$sd_var_props[o])))
    }),

  variable_selection = list(
    description = "Select the important predictors by permutation (var_selection_by_permute): predictors used more often than under permuted responses. Slower: it refits the model many times.",
    inputSchema = list(type = "object", required = list("model_id"), properties = c(model_id_prop, list(
      num_permutations = list(type = "integer", description = "Default 50."),
      num_replicates = list(type = "integer", description = "Default 5.")))),
    run = function(a) {
      fit <- get_model(a$model_id)
      sel <- quietly(var_selection_by_permute(fit, num_permutations = if (is.null(a$num_permutations)) 50L else a$num_permutations,
                                              num_replicates = if (is.null(a$num_replicates)) 5L else a$num_replicates,
                                              plot = FALSE, verbose = FALSE))
      list(selected_local = sel$important_vars_local_names, selected_global_max = sel$important_vars_global_max_names,
           selected_global_se = sel$important_vars_global_se_names,
           note = "local is the most inclusive rule, global_max the most conservative")
    }),

  convergence_diagnostics = list(
    description = "Convergence of the MCMC: R-hat across chains and effective sample sizes. Needs a model fit with num_chains >= 2.",
    inputSchema = list(type = "object", required = list("model_id"), properties = model_id_prop),
    run = function(a) {
      fit <- get_model(a$model_id)
      if (is.null(fit$num_chains) || fit$num_chains < 2) stop("this model has one chain: refit with num_chains = 4 to check convergence")
      d <- quietly(bart_machine_convergence_diagnostics(fit, verbose = FALSE))
      list(converged = d$converged, max_rhat = d$max_rhat, rhat_threshold = d$rhat_threshold, num_chains = d$num_chains,
           draws_per_chain = d$draws_per_chain, diagnostics = utils::head(d$diagnostics, 20),
           advice = if (isTRUE(d$converged)) "converged" else "not converged: refit with larger num_burn_in and num_samples")
    }),

  partial_dependence = list(
    description = "Partial dependence of the prediction on one predictor: the average prediction at quantiles of that predictor, with a credible band.",
    inputSchema = list(type = "object", required = list("model_id", "predictor"), properties = c(model_id_prop, list(
      predictor = list(type = "string"), conf_level = list(type = "number", description = "Default 0.95.")))),
    run = function(a) {
      fit <- get_model(a$model_id)
      grDevices::pdf(NULL); on.exit(grDevices::dev.off())
      pd <- quietly(pd_plot(fit, j = a$predictor, conf_level = if (is.null(a$conf_level)) 0.95 else a$conf_level, verbose = FALSE))
      list(predictor = a$predictor, partial_dependence = data.frame(value = pd$x_j_quants, average_prediction = pd$bart_avg_predictions_by_quantile,
           lower = pd$bart_avg_predictions_lower, upper = pd$bart_avg_predictions_upper))
    }),

  cross_validate = list(
    description = "Out-of-sample error by k-fold cross-validation (refits the model k times): RMSE for regression, misclassification for classification.",
    inputSchema = list(type = "object", required = list("response"), properties = c(data_props, list(
      response = list(type = "string"), k_folds = list(type = "integer", description = "Default 5."),
      num_trees = list(type = "integer", description = "Default 50."), seed = list(type = "integer", description = "Default 1.")))),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      if (is.null(a$response) || !a$response %in% names(df)) stop("response: no column named \"", a$response, "\"")
      y <- df[[a$response]]; if (is.factor(y)) y <- droplevels(y)
      cv <- quietly(k_fold_cv(df[, setdiff(names(df), a$response), drop = FALSE], y, k_folds = if (is.null(a$k_folds)) 5L else a$k_folds,
                              num_trees = if (is.null(a$num_trees)) 50L else a$num_trees, seed = if (is.null(a$seed)) 1L else a$seed, verbose = FALSE))
      cv$y_hat <- NULL; cv$folds <- NULL; cv$phat <- NULL
      cv
    }),

  save_model = list(
    description = "Save a model to a file (R's RDS format), to load it later with load_model.",
    inputSchema = list(type = "object", required = list("model_id", "path"), properties = c(model_id_prop, list(path = list(type = "string")))),
    run = function(a) { saveRDS(get_model(a$model_id), a$path); list(saved = a$path) }),

  load_model = list(
    description = "Load a model saved by save_model (or by saveRDS in R). Only load files you trust.",
    inputSchema = list(type = "object", required = list("path"), properties = list(path = list(type = "string"))),
    run = function(a) {
      if (!file.exists(a$path)) stop("path: no file at ", a$path)
      fit <- readRDS(a$path)
      if (!inherits(fit, "bartMachine")) stop("the file does not contain a bartMachine model")
      next_id <<- next_id + 1L; id <- paste0("m", next_id)
      assign(id, fit, envir = models)
      model_summary(id, fit)
    }),

  list_models = list(
    description = "The models of this session, with their summaries.",
    inputSchema = list(type = "object", properties = setNames(list(), character())),
    run = function(a) lapply(sort(ls(models)), function(id) model_summary(id, get(id, envir = models))))
)

# ---------------------------------------------------------------- protocol
to_json <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE, null = "null", na = "null", digits = I(8), dataframe = "rows")
send <- function(msg) { cat(to_json(msg), "\n", sep = ""); flush(stdout()) }
reply <- function(id, result) send(list(jsonrpc = "2.0", id = id, result = result))
fail <- function(id, code, message) send(list(jsonrpc = "2.0", id = id, error = list(code = code, message = message)))

tool_list <- function() {
  unname(lapply(names(TOOLS), function(n) list(name = n, description = TOOLS[[n]]$description, inputSchema = TOOLS[[n]]$inputSchema)))
}

handle <- function(msg) {
  id <- msg$id
  method <- msg$method
  if (is.null(method)) return(invisible())                      # a response to us: ignore
  if (is.null(id) && startsWith(method, "notifications/")) return(invisible())
  switch(method,
    initialize = reply(id, list(
      protocolVersion = if (is.null(msg$params$protocolVersion)) "2025-06-18" else msg$params$protocolVersion,
      capabilities = list(tools = setNames(list(), character())),
      serverInfo = list(name = "bartmachine", version = SERVER_VERSION),
      instructions = paste("Fit BART models (bartMachine, R) and predict with uncertainty. Start with fit_model, then use its model_id",
                           "with predict, variable_importance, partial_dependence or convergence_diagnostics. bartMachine",
                           as.character(utils::packageVersion("bartMachine"))))),
    ping = reply(id, setNames(list(), character())),
    `tools/list` = reply(id, list(tools = tool_list())),
    `tools/call` = {
      name <- msg$params$name
      if (is.null(name) || is.null(TOOLS[[name]])) return(fail(id, -32602, paste0("unknown tool: ", name)))
      args <- msg$params$arguments; if (is.null(args)) args <- list()
      result <- tryCatch(list(ok = TRUE, value = TOOLS[[name]]$run(args)),
                         error = function(e) list(ok = FALSE, value = conditionMessage(e)))
      text <- if (result$ok) as.character(to_json(result$value)) else paste("Error:", result$value)
      reply(id, list(content = list(list(type = "text", text = text)), isError = !result$ok))
    },
    if (!is.null(id)) fail(id, -32601, paste0("method not found: ", method)))
}

input <- file("stdin", open = "r")
repeat {
  line <- readLines(input, n = 1, warn = FALSE)
  if (!length(line)) break
  if (!nzchar(trimws(line))) next
  msg <- tryCatch(jsonlite::fromJSON(line, simplifyVector = FALSE), error = function(e) NULL)
  if (is.null(msg)) { fail(NULL, -32700, "parse error"); next }
  tryCatch(handle(msg), error = function(e) {
    log_err("internal error: ", conditionMessage(e))
    if (!is.null(msg$id)) fail(msg$id, -32603, conditionMessage(e))
  })
}
