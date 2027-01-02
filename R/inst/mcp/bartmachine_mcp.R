#!/usr/bin/env Rscript
# bartMachine MCP server: exposes fitting, prediction, intervals, importance, diagnostics, tests and partial dependence, and the
# causal, survival, hurdle and count models, as tools of the Model Context Protocol, so agents that don't write R can use
# bartMachine. Transport: stdio (one JSON-RPC message per line). Needs R, bartMachine (>= 2.4.0) and jsonlite. Installed with the
# package (inst/mcp/) and started by bartMachine::mcp_serve(); see mcp/README.md in the repository for the client configuration.
#
#   Rscript -e "bartMachine::mcp_serve()"    serve on stdin / stdout (or: Rscript <this file>)
#   BARTMACHINE_MCP_THREADS=4                threads for the engine (default: 2; mcp_serve(threads = 4) sets it)
#
# Models live in this process, under ids that the fit tools return, until the server stops; save_model / load_model keep them, by
# default in the engine's model file, which R and every other language of bartMachine read. Data come inline (an array of row
# objects or an object of columns) or from a CSV file. Nothing but protocol messages is ever written to stdout: the package's own
# output goes to stderr.

options(bartMachine.verbose = FALSE)   # quiet mode: no messages from building or predicting
suppressPackageStartupMessages({
  library(jsonlite)
  invisible(utils::capture.output(library(bartMachine)))
})
SERVER_VERSION <- "0.3.0"
if (utils::packageVersion("bartMachine") < "2.4.0") {
  cat("bartmachine_mcp.R needs bartMachine >= 2.4.0; this is ", as.character(utils::packageVersion("bartMachine")), "\n", sep = "", file = stderr())
  quit(status = 1)
}
threads <- suppressWarnings(as.integer(Sys.getenv("BARTMACHINE_MCP_THREADS", "2")))
invisible(utils::capture.output(set_bart_machine_num_cores(if (is.na(threads) || threads < 1) 2L else threads)))
models <- new.env()
next_id <- 0L

log_err <- function(...) cat(..., "\n", sep = "", file = stderr())
`%||%` <- function(a, b) if (is.null(a)) b else a

# What comes from the client, read exactly: R's $ takes a$time from an argument "times" if there is no "time", so these lists get a $ of their own.
exactly <- function(x) if (is.list(x)) structure(x, class = "exact_list") else x
`$.exact_list` <- function(x, name) unclass(x)[[name, exact = TRUE]]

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
as_frame <- function(data, path, what = "data") {
  if (!is.null(path)) {
    if (!file.exists(path)) stop(what, "_csv_path: no file at ", path)
    df <- utils::read.csv(path, stringsAsFactors = FALSE, check.names = FALSE)
  } else if (!is.null(data)) {
    df <- jsonlite::fromJSON(jsonlite::toJSON(data, auto_unbox = TRUE, null = "null", na = "null", digits = I(17)))   # 17 significant digits: every double round-trips exactly
    df <- as.data.frame(df, stringsAsFactors = FALSE, check.names = FALSE)
  } else stop("give the ", what, ", either inline as \"", what, "\" or as a file in \"", what, "_csv_path\"")
  if (!nrow(df)) stop("the ", what, " have no rows")
  for (j in names(df)) if (is.character(df[[j]]) || is.logical(df[[j]])) df[[j]] <- factor(df[[j]])
  df
}

column_of <- function(df, name, arg) {
  if (is.null(name) || !name %in% names(df)) stop(arg, ": no column named \"", name, "\"")
  df[[name]]
}

# The predictor columns: those given, or every column but the ones used otherwise.
predictor_frame <- function(df, predictors, used) {
  preds <- if (length(predictors)) unlist(predictors) else setdiff(names(df), used)
  bad <- setdiff(preds, names(df)); if (length(bad)) stop("predictors: no column(s) ", paste(bad, collapse = ", "))
  if (!length(preds)) stop("predictors: no predictor columns are left")
  df[, preds, drop = FALSE]
}

new_model <- function(fit) {
  next_id <<- next_id + 1L
  id <- paste0("m", next_id)
  assign(id, fit, envir = models)
  model_summary(id, fit)
}

get_model <- function(id) {
  if (is.null(id) || !exists(id, envir = models, inherits = FALSE)) {
    stop("unknown model_id \"", id, "\"; list_models shows the models of this session")
  }
  get(id, envir = models)
}

kind_of <- function(fit) {
  if (inherits(fit, "bartMachineCausal")) return("causal")
  if (inherits(fit, "bartMachineBCF")) return("bcf")
  if (inherits(fit, "bartMachineRecurrent")) return("recurrent")
  if (inherits(fit, "bartMachineSurvival")) return(fit$type)
  if (inherits(fit, "bartMachineHurdle")) return("hurdle")
  if (inherits(fit, "bartMachineCount")) return("count")
  fit$pred_type
}

is_censored <- function(fit) {
  inherits(fit, "bartMachine") && identical(fit$pred_type, "regression") &&
    (isTRUE(fit$additions$censored) || !is.null(fit$additions$upper))
}

need_kind <- function(fit, kinds, tool) {
  k <- kind_of(fit)
  if (!k %in% kinds) stop(tool, " works on ", paste(kinds, collapse = " or "), " models; this one is ", k)
  k
}

# The columns a model of bartMachine() needs of new data. fit$X has only those of the trees, without the linear part and the groups.
predictor_names <- function(fit) unique(c(colnames(fit$X), fit$additions$linear$names, fit$additions$group$name))

# The covariates of the other kinds. A Bayesian causal forest keeps its propensity scores in X as a column of its own.
covariate_names <- function(fit) if (inherits(fit, "bartMachineBCF")) setdiff(names(fit$X), "propensity") else names(fit$X)

predictors_of <- function(fit, df) {
  names_needed <- predictor_names(fit)
  missing <- setdiff(names_needed, names(df))
  if (length(missing)) stop("the data lack the predictor column(s) ", paste(missing, collapse = ", "), " that the model was fit with")
  df[, names_needed, drop = FALSE]
}

wrapper_predictors <- function(fit, df) {
  names_needed <- covariate_names(fit)
  if (is.null(names_needed)) return(df)
  missing <- setdiff(names_needed, names(df))
  if (length(missing)) stop("the data lack the covariate column(s) ", paste(missing, collapse = ", "), " that the model was fit with")
  df[, names_needed, drop = FALSE]
}

safe <- function(expr) tryCatch(expr, error = function(e) NULL)

# ---------------------------------------------------------------- plots
drawn_png <- NULL    # the image of the tool call being answered; handle() sends and clears it

# Whether the call asks for the plot: off unless it does, since an image costs the client far more than the numbers.
wants_plot <- function(a) {
  if (is.null(a$plot)) return(FALSE)
  if (!is.logical(a$plot) || length(a$plot) != 1 || is.na(a$plot)) stop("plot must be true or false")
  a$plot
}

# Runs code that draws, on a PNG device without a display, and keeps the image for the answer; returns the code's value. The device is
# closed and the file deleted whatever happens. Without `wanted`, only runs the code.
drawing <- function(wanted, expr, width = 800, height = 600) {
  if (!wanted) return(expr)
  file <- tempfile("bartmachine_mcp_", fileext = ".png")
  on.exit(unlink(file))
  cairo <- isTRUE(unname(capabilities("cairo")))
  if (!cairo && !isTRUE(unname(capabilities("png")))) {
    stop("plot: this installation of R cannot write PNG images without a display (capabilities(\"cairo\") is FALSE); call the tool without plot")
  }
  open_png <- function(...) grDevices::png(file, width = width, height = height, res = 96, ...)
  if (cairo && .Platform$OS.type == "unix") open_png(type = "cairo") else open_png()
  device <- grDevices::dev.cur()
  close_png <- function() if (device %in% grDevices::dev.list()) grDevices::dev.off(device)
  on.exit(close_png(), add = TRUE, after = FALSE)
  value <- expr
  close_png()
  if (!file.exists(file) || file.size(file) == 0) stop("plot: no image was drawn; call the tool without plot for the numbers")
  drawn_png <<- readBin(file, "raw", file.size(file))
  value
}

# Two plots of ggplot2 in one image, one above the other.
print_stacked <- function(top, bottom) {
  grid::grid.newpage()
  grid::pushViewport(grid::viewport(layout = grid::grid.layout(2, 1)))
  print(top, vp = grid::viewport(layout.pos.row = 1, layout.pos.col = 1))
  print(bottom, vp = grid::viewport(layout.pos.row = 2, layout.pos.col = 1))
  grid::popViewport()
}

# Room for a name per predictor under the axis.
width_for <- function(fit) min(1600, max(800, 100 + 20 * fit$p))

# Event histories of recurrent-event data: an array of arrays (one per row), or a column of times separated by ";".
histories_of <- function(a, df) {
  if (!is.null(a$event_times)) {
    h <- lapply(a$event_times, function(t) as.numeric(unlist(t)))
  } else if (!is.null(a$event_times_column)) {
    col <- as.character(column_of(df, a$event_times_column, "event_times_column"))
    h <- lapply(col, function(s) if (is.na(s) || !nzchar(trimws(s))) numeric(0) else as.numeric(strsplit(s, ";", fixed = TRUE)[[1]]))
  } else stop("give each row's event times: \"event_times\" (an array of arrays, one per row) or \"event_times_column\" (times separated by \";\")")
  if (length(h) != nrow(df)) stop("event_times has ", length(h), " entries but the data have ", nrow(df), " rows")
  if (any(vapply(h, anyNA, TRUE))) stop("event_times: every time must be a number")
  h
}

model_summary <- function(id, fit) {
  kind <- kind_of(fit)
  s <- list(model_id = id, kind = kind)
  if (inherits(fit, "bartMachine")) {
    s <- c(s, list(task = fit$pred_type, n = fit$n, num_predictors = length(predictor_names(fit)), predictors = I(predictor_names(fit)),
                   num_trees = fit$num_trees, num_burn_in = fit$num_burn_in, num_samples = fit$num_iterations_after_burn_in,
                   num_chains = fit$num_chains))
    if (fit$pred_type == "regression") {
      if (is_log(fit)) {
        s$response_transform <- "log"
        s <- with_scale(fit, s)
      }
      if (is.null(quantile_of(fit))) {
        s$training_rmse <- fit$rmse_train
        s$training_pseudo_r2 <- fit$PseudoRsq
        if (isTRUE(fit$additions$heteroskedastic)) {                  # its sigma is a constant; a loaded model does not know the noise of its training rows
          noise <- summary(fit, verbose = FALSE)[c("noise_sd_min", "noise_sd_median", "noise_sd_max")]
          s <- c(s, noise[!is.na(unlist(noise))])
        } else {
          s$sigma_estimate <- safe(sqrt(mean(quietly(get_sigsqs(fit, verbose = FALSE)))))
        }
      } else {                                                        # no sigma: that of the model is not the noise's
        s <- c(s, list(quantile = quantile_of(fit), k = fit$k))
        s$training_check_loss <- fit$check_loss_train
        s$training_pseudo_r1 <- fit$PseudoR1
        s$training_share_below <- fit$share_below_train
      }
      if (is_censored(fit)) s$censored <- TRUE
      if (has_free_errors(fit)) {
        s$nonparametric_errors <- TRUE
        s$mean_num_clusters <- mean(get_error_density(fit, grid = 0)$num_clusters)
      }
    } else if (fit$pred_type %in% c("multiclass", "ordinal")) {
      s$classes <- I(fit$y_levels)
      if (fit$pred_type == "multiclass") s$multiclass_method <- fit$multiclass_method
      s$training_misclassification <- fit$misclassification_error
    } else {
      s$target_level <- fit$y_levels[1]
      s$training_misclassification <- fit$misclassification_error
    }
  } else if (kind == "causal") {
    s <- c(s, list(method = fit$method %||% "s_learner", estimates = fit$estimates, num_flagged = fit$num_flagged,
                   conf_level = fit$conf_level, covariates = I(names(fit$X))))
  } else if (kind == "bcf") {
    s <- c(s, list(ate = mean(fit$ate_draws), ate_lower = unname(stats::quantile(fit$ate_draws, 0.025)),
                   ate_upper = unname(stats::quantile(fit$ate_draws, 0.975)), num_trees = fit$num_trees,
                   num_effect_trees = fit$num_effect_trees, covariates = I(covariate_names(fit))))
  } else if (kind %in% c("survival", "competing_risks", "recurrent")) {
    s <- c(s, list(counts = fit$counts, num_grid_times = length(fit$times), first_time = min(fit$times), last_time = max(fit$times),
                   num_event_types = length(fit$models), conf_level = fit$conf_level, covariates = I(names(fit$X))))
  } else if (kind == "hurdle") {
    s <- c(s, list(n = fit$num_rows, num_zeros = fit$num_zeros, log_transform = fit$log_transform, conf_level = fit$conf_level,
                   covariates = I(names(fit$X))))
  } else if (kind == "count") {
    numbers <- summary(fit, verbose = FALSE)
    s <- c(s, list(n = numbers$n, family = numbers$family, base_rate = numbers$base_rate, prior_sd = numbers$prior_sd))
    if (!is.null(numbers$dispersion)) {
      s <- c(s, list(dispersion = numbers$dispersion$mean, dispersion_lower = numbers$dispersion$lower, dispersion_upper = numbers$dispersion$upper))
    }
    s <- c(s, list(conf_level = fit$conf_level, covariates = I(names(fit$X))))
  }
  s
}

# tidy() of a plain model (the share of the splits on each predictor), without needing the generics package.
generics_tidy <- function(fit) utils::getFromNamespace("tidy.bartMachine", "bartMachine")(fit)

# Models of log(y) (response_transform = "log"): their predictions are on the scale of y, all else is about log(y), and the answers say so.
is_log <- function(fit) identical(fit$response_transform, "log")
LOG_SCALE <- "log(y): these numbers are about the model of log(y), so they do not compare with those of a model of y; predict and cross_validate are on the scale of y"
with_scale <- function(fit, answer) if (is_log(fit)) c(answer, list(scale = LOG_SCALE)) else answer

NO_PREDICTION_INTERVALS <- paste("intervals: a quantile model has no prediction intervals; for an interval that contains a new y with probability 0.9, fit two models,",
                                 "with quantile 0.05 and 0.95, and take their predictions")
# Models with nonparametric errors (nonparametric_errors = TRUE), whose sigma is the standard deviation of a mixture
has_free_errors <- function(fit) isTRUE(fit$additions$nonparametric_errors)

ORDINAL_DEPENDENCE <- "average_prediction is the average probability of the level; in latent it is the average latent mean, whose larger values mean higher levels"

# Whether the call asks for a model of log(y), after checking that the response can have one.
wants_log <- function(a, y) {
  transform <- a$response_transform %||% "none"
  if (!is.character(transform) || length(transform) != 1 || !transform %in% c("none", "log")) stop("response_transform must be one of none, log")
  if (transform == "none") return(FALSE)
  if (!is.null(a$censored_column) || !is.null(a$upper_column)) {
    stop("response_transform log does not take censored_column or upper_column: give the logarithm of the response (and of the upper ends) instead")
  }
  if (is.factor(y)) stop("response_transform: only for a regression")
  not_positive <- sum(y <= 0, na.rm = TRUE)
  if (not_positive) {
    stop("response_transform log needs a response above 0, but ", not_positive, " of the ", length(y), " values are not; for a response with zeros use fit_hurdle")
  }
  TRUE
}

# Means of a model of log(y) that a few extreme draws rule, for the warnings of an answer (R's warning names its own argument)
unreliable_means <- function(n) paste("the predictions of", n, "rows are posterior means that a few extreme draws rule, so they can be far too large: use summarize_posterior_via median")
# The value of expr, and for how many rows R warned of such means while it was made
counting_unreliable_means <- function(expr) {
  n <- 0L
  value <- withCallingHandlers(expr, warning = function(w) {
    found <- regmatches(conditionMessage(w), regexec("^The predictions of ([0-9]+) of the [0-9]+ rows are posterior means", conditionMessage(w)))[[1]]
    if (length(found)) n <<- as.integer(found[2])
  })
  list(value = value, n = n)
}
only_regression <- function(a, kind) {
  if (!is.null(a$summarize_posterior_via) && a$summarize_posterior_via != "mean" && kind != "regression") stop("summarize_posterior_via is for regression models; this one is ", kind)
}

# Quantile models (quantile): their predictions are of that quantile of y, and their errors are the check loss.
quantile_of <- function(fit) if (inherits(fit, "bartMachine")) fit$additions$quantile

# Whether the call asks for a quantile model, after checking that the other arguments and the response allow one.
wants_quantile <- function(a, y) {
  p <- a$quantile
  if (is.null(p)) return(FALSE)
  if (!is.numeric(p) || length(p) != 1 || !isTRUE(p > 0 && p < 1)) stop("quantile must be a number strictly between 0 and 1")
  if (is.factor(y)) stop("quantile: only for a regression")
  if (!is.null(a$censored_column) || !is.null(a$upper_column)) stop("quantile does not take censored_column or upper_column")
  if (isTRUE(a$heteroskedastic)) stop("quantile does not take heteroskedastic: each quantile has trees of its own, so it needs no model of the variance")
  if (identical(a$response_transform, "log")) {
    stop("quantile does not take response_transform log: give the logarithm of the response instead, and take exp() of the predictions and the credible intervals")
  }
  if (isTRUE(a$tune)) stop("quantile does not take tune: compare settings with cross_validate, which takes quantile and gives the check loss")
  TRUE
}

# variance_prior_sd is the prior of the forest of the variance.
check_noise_prior <- function(a) {
  if (!is.null(a$variance_prior_sd) && !isTRUE(a$heteroskedastic)) stop("variance_prior_sd needs heteroskedastic true")
}

# The tools for the mean of y refuse a quantile model.
not_of_quantile <- function(fit, tool) {
  if (!is.null(quantile_of(fit))) stop(tool, " does not take quantile models; this one is of the ", quantile_of(fit), " quantile")
}

# The response of an ordinal model: an ordered factor with the levels given, from the lowest to the highest.
ordered_response <- function(y, ordered_levels) {
  lv <- as.character(unlist(ordered_levels))
  bad <- setdiff(unique(as.character(stats::na.omit(y))), lv)
  if (length(bad)) stop("ordered_levels: the response has values not listed: ", paste(bad, collapse = ", "))
  factor(as.character(y), levels = lv, ordered = TRUE)
}

# What to try when a check of the noise fails.
noise_advice <- function(fit) {
  if (is_log(fit)) "fit_model heteroskedastic true, with response_transform log"
  else "fit_model heteroskedastic true or, for a positive right-skewed response, response_transform log"
}

# Drops the posterior draws from a result, which are too large for a tool answer.
without_draws <- function(x) x[!grepl("_draws$", names(x))]

# The answer of predict for survival curves, whose large part, the curves of the rows, goes to output_csv_path if the call gives one: a line per row and time.
curves_answer <- function(a, prediction_is, file_is, res) {
  if (is.null(a$output_csv_path)) return(c(list(prediction_is = prediction_is), res))
  by_row <- function(m) as.vector(t(m))
  n <- nrow(res$survival)
  table <- data.frame(row = rep(seq_len(n), each = length(res$times)), time = rep(res$times, n), survival = by_row(res$survival),
                      survival_lower = by_row(res$survival_lower), survival_upper = by_row(res$survival_upper))
  for (cause in names(res$incidence)) table[[paste0("incidence_", cause)]] <- by_row(matrix(res$incidence[[cause]], n))
  utils::write.csv(table, a$output_csv_path, row.names = FALSE)
  averages <- res[intersect(c("average_survival", "average_incidence", "median_survival", "rmst", "average_rmst", "rmst_horizon"), names(res))]
  c(list(rows = nrow(table), columns = names(table), written_to = a$output_csv_path, prediction_is = file_is), averages)
}

# ---------------------------------------------------------------- the checks of fitted models
has_rows <- function(a) !is.null(a$data) || !is.null(a$data_csv_path)
new_rows <- function(fit, df) if (inherits(fit, "bartMachine")) predictors_of(fit, df) else wrapper_predictors(fit, df)

# Whether each row of a column of the data is right-censored.
censored_rows <- function(df, name) {
  cen <- column_of(df, name, "censored_column")
  if (is.factor(cen)) as.character(cen) %in% c("TRUE", "true", "1", "yes") else as.logical(cen)
}

# The data that a check shall predict, as the arguments new_data, new_y, new_exposure and new_y_upper of bartMachine's checks; none: the folds of the training data.
checked_rows <- function(fit, a) {
  if (!has_rows(a)) {
    idle <- intersect(c("response", "exposure_column", "censored_column", "upper_column"), names(a))
    if (length(idle)) stop(paste(idle, collapse = ", "), ": only with data")
    return(list())
  }
  if (is.null(a$response)) stop("response: with data, the column of the responses")
  if (!is.null(a$censored_column) && !is.null(a$upper_column)) stop("give censored_column or upper_column, not both")
  df <- as_frame(a$data, a$data_csv_path)
  out <- list(new_data = new_rows(fit, df), new_y = column_of(df, a$response, "response"))
  if (!is.null(a$exposure_column)) out$new_exposure <- as.numeric(column_of(df, a$exposure_column, "exposure_column"))
  if (!is.null(a$censored_column)) out$new_y_upper <- ifelse(censored_rows(df, a$censored_column), Inf, out$new_y)
  if (!is.null(a$upper_column)) out$new_y_upper <- as.numeric(column_of(df, a$upper_column, "upper_column"))
  out
}

# The densities of two models are compared row by row, so their training rows must be the same, in the same order.
same_responses <- function(one, other) {
  texts <- function(fit, y) { # the model of log(y) keeps log(y)
    if (is.numeric(y)) as.character(signif(if (identical(fit$response_transform, "log")) exp(y) else y, 10)) else as.character(y)
  }
  ends <- function(fit) texts(fit, if (is.null(fit$additions$upper)) fit$y else fit$additions$upper)
  if (length(one$y) != length(other$y)) {
    stop("compare_with: the models are of ", length(one$y), " and ", length(other$y), " rows; both must be of the same rows and response")
  }
  if (!identical(texts(one, one$y), texts(other, other$y)) || !identical(ends(one), ends(other))) {
    stop("compare_with: the models have different responses, or the same in another order; both must be of the same rows and response")
  }
}

folds_args <- function(a) list(k_folds = as.integer(a$k_folds %||% 5L), seed = as.integer(a$seed %||% 1L))

# The data frame of a check, without what bartMachine keeps in its attributes.
plain_table <- function(check) as.data.frame(lapply(check, identity), check.names = FALSE, stringsAsFactors = FALSE)

# The plots of a check one above the other, if the call asks for them. heights: in pixels
draw_check <- function(a, plots, heights) {
  if (!wants_plot(a)) return(invisible())
  drawing(TRUE, quietly({
    grid::grid.newpage()
    grid::pushViewport(grid::viewport(layout = grid::grid.layout(length(plots), 1, heights = grid::unit(heights, "null"))))
    for (i in seq_along(plots)) print(plots[[i]], vp = grid::viewport(layout.pos.row = i, layout.pos.col = 1))
    grid::popViewport()
  }), 800, sum(heights))
  invisible()
}

CALIBRATED_CLASSES <- paste("bins has groups of rows with similar probabilities: observed is the share with the level, with its interval; calibration_error is the mean",
                            "distance of observed from predicted. location: is the level as frequent as predicted; spread: positive for probabilities too close to 0 and 1, negative for too cautious ones")
CALIBRATED_INTERVALS <- paste("coverage: the share of the responses in the central prediction interval of each level, with its interval. location: positive for responses above",
                              "their predictions; spread: positive for intervals that are too narrow, negative for too wide; omnibus: these and skewness together. coverage_by_prediction and the test",
                              "coverage: the share in the 90% intervals, in groups by the size of the prediction; a small p_value: they do not hold for small or for large predictions,",
                              "and heteroskedastic may help")
DENSITIES <- paste("log_density is a sum over the rows; compare it only between models of the same rows and response, with the same seed and k_folds. A difference",
                   "within about 2 of its difference_se of 0 decides nothing")

# ---------------------------------------------------------------- tool schemas
data_props <- list(
  data = list(description = "The data inline: an array of row objects ([{\"x1\": 1, \"y\": 2}, ...]) or an object of columns ({\"x1\": [...], ...}). Missing values as null.",
              type = c("array", "object")),
  data_csv_path = list(type = "string", description = "Instead of data: the path of a CSV file with a header row.")
)
model_id_prop <- list(model_id = list(type = "string", description = "An id returned by a fit tool or load_model."))
predictors_prop <- list(predictors = list(type = "array", items = list(type = "string"),
                                          description = "Predictor (covariate) columns. Default: every column not otherwise used."))
plot_prop <- function(what) list(plot = list(type = "boolean", description = paste0("Also return ", what, " as a PNG image, after the numbers (default false).")))
held_out_props <- function(what = "Rows that the model was not fitted to, with their responses") {
  data_props$data$description <- paste0(what, ", in the form of fit_model's data. Default: cross-validation of the training data, which refits the model k_folds times.")
  data_props
}
conf_prop <- list(conf_level = list(type = "number", description = "Level of the credible and prediction intervals, default 0.95."))

# The options of bartMachine that every fit tool takes.
BART_OPTIONS <- list(
  num_trees = list(type = "integer", description = "Default 50."),
  num_burn_in = list(type = "integer", description = "Default 250."),
  num_samples = list(type = "integer", description = "Posterior samples kept after burn-in. Default 1000, or 1500 for binary classification."),
  num_chains = list(type = "integer", description = "Default 1. With 4, convergence_diagnostics can check convergence (regression, binary and ordinal models)."),
  seed = list(type = "integer", description = "Default 1; results are reproducible for a given seed, whatever the number of threads."),
  k = list(type = "number", description = "Prior shrinkage of the leaf values (default 2)."),
  alpha = list(type = "number", description = "Tree prior: base of the probability of a split (default 0.95)."),
  beta = list(type = "number", description = "Tree prior: power of the depth penalty (default 2)."),
  q = list(type = "number", description = "Prior of sigma^2: quantile (default 0.9)."),
  nu = list(type = "number", description = "Prior of sigma^2: degrees of freedom (default 3)."),
  sparse = list(type = "boolean", description = "Linero's sparse Dirichlet prior on the split probabilities (default true)."),
  use_missing_data = list(type = "boolean", description = "Handle missing predictor values in the trees (default false: rows with missing predictors are an error)."),
  missing_indicators = list(type = "boolean", description = "Also add indicators of missingness as predictors (with use_missing_data).")
)
FIT_OPTIONS <- BART_OPTIONS
FIT_OPTIONS$k$description <- "Prior shrinkage of the leaf values (default 2, or 5 with quantile)."
BART_OPTIONS$num_chains$description <- "Default 1. convergence_diagnostics does not take this kind of model: to see whether the sampler matters, compare fits with different seeds."
CAUSAL_OPTIONS <- BART_OPTIONS # with the defaults of bart_machine_causal(), and of bart_machine_bcf() for method = "bcf"
CAUSAL_OPTIONS$num_trees$description <- "Default 50; for bcf 200, and 50 more for the effect."
CAUSAL_OPTIONS$num_burn_in$description <- "Default 250; for bcf 500."
CAUSAL_OPTIONS$sparse$description <- "Linero's sparse Dirichlet prior on the split probabilities (default false here, as it shrinks small average effects; not for bcf)."
COUNT_OPTIONS <- BART_OPTIONS[setdiff(names(BART_OPTIONS), c("q", "nu"))] # a count model has no error variance
bart_args <- function(a) {
  # num_chains defaults to 1, as the schema says: bartMachine's own default is a chain per thread, which would make seeded results
  # depend on BARTMACHINE_MCP_THREADS
  args <- list(seed = as.integer(a$seed %||% 1L), num_chains = as.integer(a$num_chains %||% 1L))
  for (opt in setdiff(names(BART_OPTIONS), c("seed", "num_chains"))) if (!is.null(a[[opt]])) args[[opt]] <- a[[opt]]
  args
}
schema <- function(required, ...) list(type = "object", required = as.list(required), properties = c(...))

# ---------------------------------------------------------------- tools
TOOLS <- list(
  fit_model = list(
    description = paste("Fit a BART model (bartMachine) for regression or classification. Returns a model_id for the other tools and a summary",
                        "(training fit, sigma). Character or boolean columns become factors; a response with two values gives a classification model,",
                        "with more values a multiclass model (see multiclass_method), and with ordered_levels an ordinal model. Also: censored",
                        "regression (e.g. of log survival times; then predict with times gives survival curves), heteroskedastic noise, a linear",
                        "part, random intercepts, models of log(y) for a positive right-skewed response (response_transform), errors that are not normal",
                        "(nonparametric_errors) and models of a quantile of y instead of its mean (quantile). For other questions: fit_causal",
                        "(the effect of a treatment), fit_survival and fit_recurrent (times to events), fit_count (counts), fit_hurdle (amounts",
                        "with many zeros)."),
    inputSchema = schema("response", data_props, predictors_prop, list(
      response = list(type = "string", description = "Name of the response column."),
      task = list(type = "string", enum = list("auto", "regression", "classification"), description = "Default auto: classification if the response is text, boolean or has only the values 0/1."),
      multiclass_method = list(type = "string", enum = list("probit_independent", "probit", "sequential", "logit"), description = "More than two classes only: multinomial probit with independent utilities (default), with correlated utilities, sequential binary models, or multinomial logistic regression."),
      class_order = list(type = "array", items = list(type = "string"), description = "Multiclass: the order of the classes (default: sorted)."),
      reference_class = list(type = "string", description = "Multiclass probit: the reference class."),
      ordered_levels = list(type = "array", items = list(type = "string"), description = "Makes an ordinal model: the response's levels from lowest to highest (three or more)."),
      ordinal_link = list(type = "string", enum = list("probit", "cloglog"), description = "Ordinal models: the link (default probit)."),
      censored_column = list(type = "string", description = "Regression: a column, true (or 1) where the response is right-censored (known only to be at least its value)."),
      upper_column = list(type = "string", description = "Regression with interval censoring: a column with the upper ends of the intervals (the response holds the lower ends)."),
      heteroskedastic = list(type = "boolean", description = paste(
        "Regression: the noise variance varies with the predictors (a second forest), so the prediction intervals are wider",
        "where the noise is larger. To see whether it helps, compare log_density of cross_validate with and without it.",
        "The summary then has the smallest, median and largest standard deviation of the noise over the training rows",
        "(noise_sd_min, noise_sd_median, noise_sd_max) in place of sigma_estimate.")),
      variance_prior_sd = list(type = "number", description = paste(
        "With heteroskedastic: how much the noise may vary a priori, from 0.01 to 10 (default 1.5). Its standard deviation is",
        "within a factor of exp(variance_prior_sd) of the overall one with a probability of about 95%. Try 0.75 if a small",
        "group of rows with responses far from the rest is predicted badly.")),
      nonparametric_errors = list(type = "boolean", description = paste(
        "Regression: do not assume normal errors. Their distribution, the same for every row, is a mixture of normals estimated with the trees",
        "(nonparametric errors, DPMBART), so skewed, multimodal or heavy-tailed errors get prediction intervals of their shape. error_density",
        "shows it. Goes with linear_covariates only.")),
      error_prior = list(type = "object", description = paste(
        "With nonparametric_errors: parts of the prior, each optional: nu (default 10), q (0.95), mean_scale (10), max_clusters (a tenth of the",
        "rows), power (0.5), concentration (sampled unless it is given).")),
      response_transform = list(type = "string", enum = list("none", "log"), description = paste(
        "Regression with a response above 0: log models log(y) and predicts on the scale of y. Try it when y is positive and right-skewed. It wins",
        "when effects and noise are multiplicative (they act in percent) and loses when effects are additive, so compare it with none (the default)",
        "out of sample on the scale of y: cross_validate with the same argument. Not with censoring or classification.")),
      quantile = list(type = "number", description = paste(
        "Regression: a probability strictly between 0 and 1, to model that quantile of y given the predictors instead of its mean (0.5: the median).",
        "Its error is the check loss, and it has credible but no prediction intervals: for an interval that contains a new y with probability 0.9, fit",
        "two models, with 0.05 and 0.95. Not with censoring, heteroskedastic, response_transform log or tune.")),
      linear_covariates = list(type = "array", items = list(type = "string"), description = "Numeric predictor columns that get a linear part as well."),
      random_intercepts = list(type = "string", description = "A text predictor column whose groups get random intercepts."),
      prob_rule_class = list(type = "number", description = "Binary classification: the probability above which predict type class gives the target level (default 0.5)."),
      tune = list(type = "boolean", description = "Choose k, nu/q and the number of trees by cross-validation (bartMachineCV), also for multiclass and ordinal models; slower. With response_transform log the errors that choose are those of log(y). Of the additions to the trees of a regression it takes only heteroskedastic."),
      k_folds = list(type = "integer", description = "With tune: the number of folds (default 5).")
    ), FIT_OPTIONS),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      y <- column_of(df, a$response, "response")
      extra <- c(a$censored_column, a$upper_column)
      X <- predictor_frame(df, a$predictors, c(a$response, extra))
      task <- a$task %||% "auto"
      if (!is.null(a$ordered_levels)) {
        y <- ordered_response(y, a$ordered_levels)
      } else {
        if (task == "auto") task <- if (is.factor(y) || (is.numeric(y) && all(stats::na.omit(y) %in% c(0, 1)))) "classification" else "regression"
        if (task == "classification") {
          y <- factor(y)
          if (nlevels(y) < 2) stop("classification needs a response with at least two values; this one has ", nlevels(y))
        } else if (!is.numeric(y)) stop("regression needs a numeric response; \"", a$response, "\" is not")
      }
      if (anyNA(y)) stop("the response has missing values: drop those rows first")
      args <- c(list(X = X, y = y, verbose = FALSE), bart_args(a))
      if (wants_quantile(a, y)) args$quantile <- a$quantile
      if (wants_log(a, y)) args$response_transform <- "log"
      if (!is.null(a$censored_column)) {
        args$censored <- censored_rows(df, a$censored_column)
      }
      if (!is.null(a$upper_column)) args$y_upper <- as.numeric(column_of(df, a$upper_column, "upper_column"))
      for (opt in c("multiclass_method", "reference_class", "ordinal_link", "heteroskedastic", "variance_prior_sd", "nonparametric_errors", "error_prior", "random_intercepts", "prob_rule_class")) {
        if (!is.null(a[[opt]])) args[[opt]] <- a[[opt]]
      }
      check_noise_prior(a)
      if (!is.null(a$class_order)) args$class_order <- as.character(unlist(a$class_order))
      if (!is.null(a$linear_covariates)) args$linear_covariates <- as.character(unlist(a$linear_covariates))
      if (isTRUE(a$tune)) {
        if (!is.null(args$num_trees)) { args$num_trees_cvs <- args$num_trees; args$num_trees <- NULL }
        args$k <- NULL
        if (!is.null(a$k_folds)) args$k_folds <- as.integer(a$k_folds)
        fit <- quietly(do.call(bartMachineCV, args))
      } else fit <- quietly(do.call(bartMachine, args))
      new_model(fit)
    }),

  fit_causal = list(
    description = paste("Estimate the causal effect of a binary treatment (bart_machine_causal): the average effects ATE, ATT and ATC with credible",
                        "intervals, flags for units without common support, and a model_id whose predict gives the effect at new covariates.",
                        "num_flagged counts the units whose counterfactual is much more uncertain than the factual predictions are (little overlap); they stay in",
                        "the averages unless exclude_flagged.",
                        "method s_learner (default) fits one BART model with the treatment as a covariate; bcf fits a Bayesian causal forest",
                        "(a separate, more strongly shrunk forest for the effect; numeric response only)."),
    inputSchema = schema(c("response", "treatment"), data_props, predictors_prop, list(
      response = list(type = "string", description = "The outcome column: numeric, or with two values for a binary outcome."),
      treatment = list(type = "string", description = "The treatment column: 0/1, boolean, or two values (the second in sorted order is the treatment)."),
      method = list(type = "string", enum = list("s_learner", "bcf"), description = "Default s_learner."),
      propensity = list(type = "boolean", description = "Estimate the propensity score and add it as a covariate (default true)."),
      event_level = list(type = "string", description = "Binary outcome: the value whose probability the effects are on (default: the second in sorted order, or true)."),
      exclude_flagged = list(type = "boolean", description = "Leave the units without common support out of the averages (default false)."),
      sparse_covariates_only = list(type = "boolean", description = paste("The sparse prior for the covariates but not for the treatment and the propensity score, which have",
        "a fixed share of the splits (default false). For observational studies with a numeric response",
        "and many covariates of which few matter; not for bcf, nor with sparse false."))
    ), conf_prop, CAUSAL_OPTIONS),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      y <- column_of(df, a$response, "response")
      z <- column_of(df, a$treatment, "treatment")
      X <- predictor_frame(df, a$predictors, c(a$response, a$treatment))
      if (anyNA(y) || anyNA(z)) stop("the response and the treatment must have no missing values: drop those rows first")
      args <- c(list(X = X, treatment = z, y = y, conf_level = a$conf_level %||% 0.95), bart_args(a))
      for (opt in c("method", "propensity", "event_level", "exclude_flagged", "sparse_covariates_only")) if (!is.null(a[[opt]])) args[[opt]] <- a[[opt]]
      new_model(quietly(do.call(bart_machine_causal, args)))
    }),

  fit_survival = list(
    description = paste("Fit a discrete-time survival model (bart_machine_survival) or, when the event column has more than one type of event,",
                        "a competing-risks model (bart_machine_competing_risks). Returns a model_id: predict gives survival curves (or",
                        "cumulative incidence per cause), median survival and restricted mean survival time per row; hazard_ratio compares",
                        "two groups of rows."),
    inputSchema = schema(c("time", "event"), data_props, predictors_prop, list(
      time = list(type = "string", description = "The column of positive event or censoring times."),
      event = list(type = "string", description = "The event column: 0 for censored, 1 for an event; or 0 and 1, ..., C for C competing types of event."),
      num_time_points = list(type = "integer", description = "Use this many quantiles of the times as the grid instead of every distinct time (smaller, faster; fewer points if quantiles coincide).")
    ), conf_prop, BART_OPTIONS),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      time <- column_of(df, a$time, "time")
      event <- column_of(df, a$event, "event")
      if (is.factor(event)) event <- as.character(event)
      event <- if (is.logical(event)) as.integer(event) else suppressWarnings(as.integer(as.character(event)))
      if (anyNA(event) || anyNA(time)) stop("time and event must be numbers without missing values (event: 0 censored, 1..C the type of event)")
      X <- predictor_frame(df, a$predictors, c(a$time, a$event))
      args <- c(list(X = X, time = as.numeric(time), event = event, conf_level = a$conf_level %||% 0.95), bart_args(a))
      if (!is.null(a$num_time_points)) args$num_time_points <- as.integer(a$num_time_points)
      f <- if (max(event) > 1) bart_machine_competing_risks else bart_machine_survival
      new_model(quietly(do.call(f, args)))
    }),

  fit_recurrent = list(
    description = paste("Fit a model of recurrent events (bart_machine_recurrent): each row is a subject followed up to end_time, with the times",
                        "of its events. predict gives the expected number of events by each time and the intensity, for new subjects with",
                        "their own histories."),
    inputSchema = schema("end_time", data_props, predictors_prop, list(
      end_time = list(type = "string", description = "The column of each subject's end of follow-up."),
      event_times = list(type = "array", items = list(type = "array", items = list(type = "number")), description = "Each row's event times, an array per row in the order of the data (empty for none)."),
      event_times_column = list(type = "string", description = "Instead of event_times: a column with each row's event times separated by \";\" (empty for none)."),
      num_time_points = list(type = "integer", description = "Use this many quantiles of the times as the grid.")
    ), conf_prop, BART_OPTIONS),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      end_time <- as.numeric(column_of(df, a$end_time, "end_time"))
      h <- histories_of(a, df)
      X <- predictor_frame(df, a$predictors, c(a$end_time, a$event_times_column))
      args <- c(list(X = X, event_times = h, end_time = end_time, conf_level = a$conf_level %||% 0.95), bart_args(a))
      if (!is.null(a$num_time_points)) args$num_time_points <- as.integer(a$num_time_points)
      new_model(quietly(do.call(bart_machine_recurrent, args)))
    }),

  fit_hurdle = list(
    description = paste("Fit a two-part (hurdle) model for a non-negative response with many zeros, such as spending (bart_machine_hurdle):",
                        "one model of whether y > 0 and one of the positive values. predict gives E(y | x) with credible and prediction",
                        "intervals, P(y = 0 | x) and E(y | x, y > 0)."),
    inputSchema = schema("response", data_props, predictors_prop, list(
      response = list(type = "string", description = "The non-negative response column, with some zeros and at least 5 positive values."),
      log_transform = list(type = "boolean", description = "Model the positive part on the log scale (default true), so predictions are positive.")
    ), conf_prop, BART_OPTIONS),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      y <- column_of(df, a$response, "response")
      if (!is.numeric(y) || anyNA(y)) stop("the response must be numeric without missing values")
      X <- predictor_frame(df, a$predictors, a$response)
      args <- c(list(X = X, y = y, conf_level = a$conf_level %||% 0.95), bart_args(a))
      if (!is.null(a$log_transform)) args$log_transform <- isTRUE(a$log_transform)
      new_model(quietly(do.call(bart_machine_hurdle, args)))
    }),

  fit_count = list(
    description = paste("Fit a model of counts, such as events per person or claims per policy (bart_machine_count): log-linear BART, Poisson or negative",
                        "binomial. With exposure_column (hours, population, ...) the expected count of a row is its exposure times its rate. predict gives",
                        "expected counts with credible intervals, prediction intervals of new counts and P(y = 0 | x)."),
    inputSchema = schema("response", data_props, predictors_prop, list(
      response = list(type = "string", description = "The column of counts: whole numbers, not negative and not all 0."),
      family = list(type = "string", enum = list("poisson", "negative_binomial"), description = "negative_binomial for counts that vary more than Poisson ones: the variance is mean + mean^2 / kappa, with kappa estimated. Default poisson."),
      exposure_column = list(type = "string", description = "A column of positive exposures, which multiply the expected counts (default: 1 each). It is not used as a predictor."),
      prior_sd = list(type = "number", description = "The prior standard deviation of log(rate) (default: from the counts and k)."),
      dispersion_prior = list(type = "array", items = list(type = "number"), description = "Negative binomial: a and b of the prior kappa / (1 + kappa) ~ Beta(a, b) (default 5, 3).")
    ), conf_prop, COUNT_OPTIONS),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      y <- column_of(df, a$response, "response")
      if (!is.numeric(y) || anyNA(y)) stop("the response must be numeric without missing values")
      X <- predictor_frame(df, a$predictors, c(a$response, a$exposure_column))
      args <- c(list(X = X, y = y, conf_level = a$conf_level %||% 0.95), bart_args(a))
      if (!is.null(a$family)) args$family <- a$family
      if (!is.null(a$exposure_column)) args$exposure <- as.numeric(column_of(df, a$exposure_column, "exposure_column"))
      if (!is.null(a$prior_sd)) args$prior_sd <- a$prior_sd
      if (!is.null(a$dispersion_prior)) args$dispersion_prior <- as.numeric(unlist(a$dispersion_prior))
      new_model(quietly(do.call(bart_machine_count, args)))
    }),

  predict = list(
    description = paste("Predict with a model at new rows. Regression: posterior mean of f(x), optionally with credible intervals (for f(x)) or",
                        "prediction intervals (for a new y), all on the scale of y also for a model of log(y); with times, a censored regression gives survival curves. Classification:",
                        "probability of the target level, or the class; multiclass: one probability per class, or the class. Causal: the effect",
                        "at each row with its interval. Survival and competing risks: curves, median survival and RMST per row, and the average curve over the rows with its",
                        "interval (average_survival, average_incidence: for a population). The curves are steps: the value at a grid time holds until the next one.",
                        "Recurrent events: expected",
                        "events (the rows need their histories). Hurdle: E(y | x) with intervals, P(y = 0) and the positive mean.",
                        "Counts: the expected count with intervals and P(y = 0), for the exposures in exposure_column."),
    inputSchema = schema("model_id", model_id_prop, data_props, list(
      intervals = list(type = "string", enum = list("none", "credible", "prediction"), description = "Regression only. Default none."),
      summarize_posterior_via = list(type = "string", enum = list("mean", "median", "mode"), description = paste(
        "Regression: what the prediction is of the posterior draws: their mean (default), median or mode. For a model of log(y) with heteroskedastic noise take the median:",
        "a few extreme draws can make the mean far too large.")),
      type = list(type = "string", enum = list("prob", "class"), description = "Classification only. Default prob."),
      times = list(type = "array", items = list(type = "number"), description = "Censored regression only: the times at which to give the survival curve. A model of fit_survival has the grid of its fit."),
      log_scale = list(type = "boolean", description = "Censored regression with times: true (default) if the response is the log of the time."),
      rmst_horizon = list(type = "number", description = "Survival: the end of the restricted mean survival time (default: the last grid time)."),
      propensity_column = list(type = "string", description = "Causal models given their propensity scores: the column with those of the new rows."),
      end_time = list(type = "string", description = "Recurrent events: the column of the new rows' end of follow-up."),
      event_times = list(type = "array", items = list(type = "array", items = list(type = "number")), description = "Recurrent events: the new rows' event times."),
      event_times_column = list(type = "string", description = "Recurrent events: instead of event_times, a column of times separated by \";\"."),
      exposure_column = list(type = "string", description = "Counts: the column with the new rows' exposures (default: 1 each, which gives the rates)."),
      output_csv_path = list(type = "string", description = "Write the predictions of the rows to this CSV file instead of returning them (for large data): a line per row or, for survival curves, which are large, a line per row and time; the averages, medians and RMST are still returned.")
    ), conf_prop),
    run = function(a) {
      fit <- get_model(a$model_id)
      kind <- kind_of(fit)
      only_regression(a, kind)
      df <- as_frame(a$data, a$data_csv_path)
      level <- a$conf_level %||% 0.95
      table <- NULL; extra <- list()
      if (inherits(fit, "bartMachine")) {
        X <- predictors_of(fit, df)
        if (!is.null(a$times)) {
          if (!is_censored(fit)) stop("times: only a censored regression model (fit_model with censored_column) gives survival curves")
          res <- quietly(bart_machine_aft_survival(fit, X, times = as.numeric(unlist(a$times)), log_scale = a$log_scale %||% TRUE,
                                                   conf_level = level, rmst_horizon = a$rmst_horizon))
          return(curves_answer(a, "survival curves of an accelerated failure time model", "survival curves, a line per row and time", without_draws(res)))
        }
        if (kind %in% c("multiclass", "ordinal")) {
          type <- a$type %||% "prob"
          p <- quietly(predict(fit, X, type = type))
          table <- if (type == "prob") as.data.frame(p) else data.frame(prediction = p)
          note <- if (type == "prob") "probability of each class (one column per class)" else "predicted class (the most probable)"
        } else if (kind == "classification") {
          type <- a$type %||% "prob"
          table <- data.frame(prediction = quietly(predict(fit, X, type = type)))
          note <- if (type == "prob") paste0("probability of \"", fit$y_levels[1], "\"") else "predicted class"
        } else {
          via <- a$summarize_posterior_via %||% "mean"
          predicted <- quietly(counting_unreliable_means(predict(fit, X, summarize_posterior_via = via)))
          table <- data.frame(prediction = predicted$value)
          if (predicted$n > 0) extra$warnings <- I(unreliable_means(predicted$n))
          intervals <- a$intervals %||% "none"
          if (intervals == "prediction" && !is.null(quantile_of(fit))) stop(NO_PREDICTION_INTERVALS)
          if (intervals == "credible") table <- cbind(table, quietly(calc_credible_intervals(fit, X, conf_level = level)))
          if (intervals == "prediction") table <- cbind(table, quietly(calc_prediction_intervals(fit, X, conf_level = level)))
          note <- if (is_log(fit)) paste("posterior", via, "of E(y | x), on the scale of y (the model is one of log(y))")
                  else if (!is.null(quantile_of(fit))) paste0("posterior ", via, " of the ", quantile_of(fit), " quantile of y given x")
                  else paste("posterior", via, "of f(x)")
        }
      } else if (kind == "causal") {
        X <- wrapper_predictors(fit, df)
        prop <- if (!is.null(a$propensity_column)) as.numeric(column_of(df, a$propensity_column, "propensity_column")) else NULL
        res <- quietly(predict(fit, X, new_propensity = prop, conf_level = level))
        table <- cbind(res$cate, mu_0 = res$mu_0, mu_1 = res$mu_1)
        note <- "conditional average treatment effect at each row (estimate, sd, interval), and the predicted outcome without (mu_0) and with (mu_1) treatment"
      } else if (kind == "bcf") {
        X <- wrapper_predictors(fit, df)
        prop <- if (!is.null(a$propensity_column)) as.numeric(column_of(df, a$propensity_column, "propensity_column")) else NULL
        res <- quietly(bcf_effects(fit, new_data = X, propensity = prop, conf_level = level))
        table <- data.frame(cate = res$cate, lower = res$intervals[, 1], upper = res$intervals[, 2])
        extra$ate <- mean(res$ate_draws)
        note <- "treatment effect b(x) at each row with its credible interval; ate is their mean"
      } else if (kind %in% c("survival", "competing_risks")) {
        X <- wrapper_predictors(fit, df)
        res <- quietly(predict(fit, X, conf_level = level, rmst_horizon = a$rmst_horizon))
        if (!is.null(res$incidence)) {   # rows x times x causes: one matrix per cause
          for (nm in c("incidence", "incidence_lower", "incidence_upper")) {
            arr <- res[[nm]]
            res[[nm]] <- stats::setNames(lapply(seq_len(dim(arr)[3]), function(c) arr[, , c, drop = TRUE]), paste0("cause_", seq_len(dim(arr)[3])))
          }
        }
        return(curves_answer(a, paste("survival curves: survival[row][time] at the grid times, each value up to the next one; also median survival (Inf: the curve stays above 1/2) and RMST per row,",
                                      "and average_survival and average_rmst over the rows"),
                             "survival curves, a line per row and grid time", without_draws(res)))
      } else if (kind == "recurrent") {
        X <- wrapper_predictors(fit, df)
        if (is.null(a$end_time)) stop("end_time: recurrent-event predictions need the column of the new rows' end of follow-up")
        end_time <- as.numeric(column_of(df, a$end_time, "end_time"))
        res <- quietly(predict(fit, X, event_times = histories_of(a, df), end_time = end_time, conf_level = level))
        table <- res$expected_events
        extra$records <- res$records
        note <- "expected number of events of each row by its end time; records holds the intensity and cumulative events at each grid time"
      } else if (kind == "hurdle") {
        X <- wrapper_predictors(fit, df)
        table <- quietly(predict(fit, X, conf_level = level))$summary
        note <- "y_hat = E(y | x) with credible (ci_) and prediction (pi_) intervals, prob_zero = P(y = 0 | x), positive_mean = E(y | x, y > 0)"
      } else if (kind == "count") {
        X <- wrapper_predictors(fit, df)
        exposure <- if (!is.null(a$exposure_column)) as.numeric(column_of(df, a$exposure_column, "exposure_column")) else NULL
        table <- quietly(predict(fit, X, exposure = exposure, conf_level = level))$summary
        note <- paste0("y_hat = expected count", if (is.null(exposure)) " for an exposure of 1", " with credible (ci_) and prediction (pi_, of a new count) intervals, prob_zero = P(y = 0 | x)")
      } else stop("predict does not know models of kind ", kind)
      if (!is.null(a$output_csv_path)) {
        utils::write.csv(table, a$output_csv_path, row.names = FALSE)
        return(c(list(rows = nrow(table), columns = names(table), written_to = a$output_csv_path, prediction_is = note), extra[intersect(names(extra), c("ate", "warnings"))]))
      }
      c(list(prediction_is = note, predictions = table), extra)
    }),

  hazard_ratio = list(
    description = "Hazard ratio of two groups of rows under a survival or competing-risks model (bart_machine_hazard_ratio): at each grid time and on average, with credible intervals.",
    inputSchema = schema(c("model_id"), model_id_prop, list(
      data_1 = list(type = c("array", "object"), description = "Rows of the first group (numerator), inline."),
      data_1_csv_path = list(type = "string", description = "Instead of data_1: a CSV file."),
      data_0 = list(type = c("array", "object"), description = "Rows of the second group (denominator), inline."),
      data_0_csv_path = list(type = "string", description = "Instead of data_0: a CSV file."),
      event = list(type = "integer", description = "Competing risks: the type of event whose hazards are compared (default 1).")
    ), conf_prop),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, c("survival", "competing_risks"), "hazard_ratio")
      d1 <- wrapper_predictors(fit, as_frame(a$data_1, a$data_1_csv_path, "data_1"))
      d0 <- wrapper_predictors(fit, as_frame(a$data_0, a$data_0_csv_path, "data_0"))
      hr <- quietly(bart_machine_hazard_ratio(fit, d1, d0, event = as.integer(a$event %||% 1L), conf_level = a$conf_level %||% fit$conf_level))
      hr$time <- trimws(hr$time)
      list(hazard_ratio = hr, note = "one row per grid time and a last row \"average\"; estimate is the posterior mean of the ratio")
    }),

  summarize_model = list(
    description = "Everything about a model in one answer: its kind, settings, training fit (or causal estimates, event counts, ...), for a plain model summary()'s numbers by name and the share of the splits on each predictor, and R's printed summary as text. summary has sampling_error for two chains or more: the variance of the mean prediction between runs, as a share of the variance of the response; more samples or chains lower it.",
    inputSchema = schema("model_id", model_id_prop, plot_prop("the plot of the fitted against the actual training values (regression only)")),
    run = function(a) {
      fit <- get_model(a$model_id)
      if (wants_plot(a)) {
        if (kind_of(fit) != "regression") stop("plot: the plot of the fitted against the actual values is for regression models; this one is ", kind_of(fit))
        drawing(TRUE, quietly(plot_y_vs_yhat(fit)), 700, 700)
      }
      s <- model_summary(a$model_id, fit)
      text <- utils::capture.output(numbers <- if (inherits(fit, "bartMachine")) summary(fit) else print(fit))
      if (inherits(fit, "bartMachine")) {
        s$summary <- numbers                                        # the numbers summary() prints, by name
        s$inclusion <- safe(utils::head(generics_tidy(fit), 20))
      }
      c(s, list(printed_summary = paste(text, collapse = "\n")))
    }),

  variable_importance = list(
    description = paste("How often each predictor is used in the trees (inclusion proportions, averaged over several short refits), highest first. A factor has a share",
                        "per level (add them up for the column); a predictor that strong ones leave few splits can still matter: importance_test."),
    inputSchema = schema("model_id", model_id_prop, list(num_replicates = list(type = "integer", description = "Default 5.")),
                         plot_prop("a bar chart of the inclusion proportions")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, c("regression", "classification", "multiclass", "ordinal"), "variable_importance")
      not_of_quantile(fit, "variable_importance")
      wanted <- wants_plot(a)                                       # these functions draw what they plot only when verbose
      imp <- drawing(wanted, quietly(investigate_var_importance(fit, num_replicates = a$num_replicates %||% 5L, plot = wanted, verbose = wanted)),
                     width_for(fit))
      o <- order(-imp$avg_var_props)
      out <- data.frame(predictor = names(imp$avg_var_props)[o], inclusion_proportion = unname(imp$avg_var_props[o]))
      if (!is.null(imp$sd_var_props)) out$sd <- unname(imp$sd_var_props[o])   # multiclass models have no sd over replicates
      with_scale(fit, list(importance = out))
    }),

  variable_selection = list(
    description = paste("Select the important predictors by permutation (var_selection_by_permute): predictors used more often than under permuted responses.",
                        "Not selected does not mean unimportant: a few strong predictors take most of the splits, and each level of a factor is judged alone. To ask",
                        "whether a column matters use importance_test. Slower: it refits the model many times."),
    inputSchema = schema("model_id", model_id_prop, list(
      num_permutations = list(type = "integer", description = "Default 50."),
      num_replicates = list(type = "integer", description = "Default 5.")),
      plot_prop("the plots of the inclusion proportions with the cutoffs of the three rules")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, c("regression", "classification", "ordinal"), "variable_selection")
      not_of_quantile(fit, "variable_selection")
      wanted <- wants_plot(a)
      sel <- drawing(wanted, quietly(var_selection_by_permute(fit, num_permutations = a$num_permutations %||% 50L, num_replicates = a$num_replicates %||% 5L,
                                                              plot = wanted, verbose = wanted)), width_for(fit), 800)
      with_scale(fit, list(selected_local = I(sel$important_vars_local_names), selected_global_max = I(sel$important_vars_global_max_names),
                           selected_global_se = I(sel$important_vars_global_se_names),
                           note = "local is the most inclusive rule, global_max the most conservative"))
    }),

  importance_test = list(
    description = paste("Permutation test of whether predictors matter (cov_importance_test): refits the model with the given predictors permuted",
                        "and compares the fit. With no predictors, the omnibus test of all of them. Slower: it refits num_permutations times."),
    inputSchema = schema("model_id", model_id_prop, list(
      predictors = list(type = "array", items = list(type = "string"), description = "The predictors to test together (default: all, the omnibus test)."),
      num_permutations = list(type = "integer", description = "Default 100.")),
      plot_prop("the histogram of the errors under permutation, with the observed error")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, c("regression", "classification", "multiclass", "ordinal"), "importance_test")
      not_of_quantile(fit, "importance_test")
      covs <- if (length(a$predictors)) as.character(unlist(a$predictors)) else NULL
      wanted <- wants_plot(a)
      t <- drawing(wanted, quietly(cov_importance_test(fit, covariates = covs, num_permutations = as.integer(a$num_permutations %||% 100L),
                                                       plot = wanted, verbose = wanted)))
      with_scale(fit, list(
        pval = t$pval, observed_error_estimate = t$observed_error_estimate,
        permuted_error = as.list(stats::quantile(t$permutation_samples_of_error, c(0, 0.05, 0.5, 0.95, 1))),
        tested = if (is.null(covs)) "all predictors (omnibus)" else I(covs),
        note = paste0("the error is ", switch(kind_of(fit), ordinal = "the ranked probability score", multiclass = "the multiclass Brier score",
                                              "the pseudo-R^2 for regression and the misclassification error for classification"),
                      "; a small pval means the predictors matter")))
    }),

  linearity_test = list(
    description = "Permutation test of whether a linear model is enough (linearity_test): fits BART to the residuals of a linear regression of the response on the predictors; a small pval means there is structure the linear model misses.",
    inputSchema = schema("response", data_props, predictors_prop, list(
      response = list(type = "string", description = "The numeric response column."),
      num_permutations = list(type = "integer", description = "Default 100."),
      seed = list(type = "integer", description = "Default 1.")),
      plot_prop("the histogram of the pseudo-R^2 under permutation, with the observed one")),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      y <- column_of(df, a$response, "response")
      if (!is.numeric(y) || anyNA(y)) stop("linearity_test needs a numeric response without missing values")
      X <- predictor_frame(df, a$predictors, a$response)
      wanted <- wants_plot(a)
      t <- drawing(wanted, quietly(linearity_test(X = X, y = y, num_permutations = as.integer(a$num_permutations %||% 100L), plot = wanted,
                                                  verbose = wanted, seed = as.integer(a$seed %||% 1L), num_chains = 1L)))   # as bart_args()
      list(pval = t$pval, observed_error_estimate = t$observed_error_estimate,
           note = "a small pval means BART finds structure in the linear model's residuals, i.e. the relationship is not linear")
    }),

  error_assumptions = list(
    description = "Check the regression model's error assumptions (check_assumption_error_normality): the Shapiro-Wilk p-value for normal residuals, and the residuals' spread by decile of the fitted values for heteroskedasticity (check_assumption_homoskedasticity tests it).",
    inputSchema = schema("model_id", model_id_prop, plot_prop("the normal QQ plot of the residuals and the residuals against the fitted values")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, "regression", "error_assumptions")
      not_of_quantile(fit, "error_assumptions")
      normality <- quietly(check_assumption_error_normality(fit, plot = FALSE))   # refuses models without their training data
      if (wants_plot(a)) {
        residual_plot <- utils::getFromNamespace("residual_plot", "bartMachine")(fit$y, fit$y_hat, "yhats")
        drawing(TRUE, quietly(print_stacked(attr(normality, "plot"), residual_plot)), 700, 900)
      }
      es <- fit$residuals
      normal_p <- normality$p_value[normality$test == "shapiro_wilk"]
      bins <- cut(fit$y_hat, unique(stats::quantile(fit$y_hat, seq(0, 1, 0.1))), include.lowest = TRUE)
      spread <- data.frame(fitted_decile = levels(bins), mean_fitted = as.numeric(tapply(fit$y_hat, bins, mean)),
                           residual_sd = as.numeric(tapply(es, bins, stats::sd)), n = as.integer(table(bins)))
      with_scale(fit, list(
        normality_pval = normal_p, residual_sd = stats::sd(es), residual_sd_by_fitted = spread,
        note = paste0("a small normality_pval suggests non-normal errors; a residual_sd that grows or shrinks across deciles suggests heteroskedasticity: try ",
                      noise_advice(fit))))
    }),

  error_density = list(
    description = paste("The estimated density of the errors of a regression fitted with nonparametric_errors (get_error_density): at each error",
                        "y - E(y | x) the posterior mean of the density with a credible interval, and the number of clusters of the mixture."),
    inputSchema = schema("model_id", model_id_prop, list(
      grid = list(type = "array", items = list(type = "number"), description = paste(
        "The errors at which the density is wanted. Default: 21 equally spaced values between the 0.001 and the 0.999 quantile of an error."))),
      conf_prop),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, "regression", "error_density")
      d <- get_error_density(fit, grid = if (!is.null(a$grid)) as.numeric(unlist(a$grid)), conf_level = a$conf_level %||% 0.95)
      shown <- if (is.null(a$grid)) seq(1, length(d$grid), by = 10) else seq_along(d$grid)
      list(density = data.frame(error = d$grid, density = d$density, lower = d$intervals[, 1], upper = d$intervals[, 2])[shown, ],
           error_sd = sqrt(mean(get_sigsqs(fit))), mean_num_clusters = mean(d$num_clusters),
           note = paste("density is the predictive density of an error; a normal density with standard deviation error_sd has its peak at 0",
                        "with the height 0.399 / error_sd"))
    }),

  check_assumption_homoskedasticity = list(
    description = paste("Test whether a regression model's noise has constant variance (check_assumption_homoskedasticity): Koenker's Breusch-Pagan",
                        "test (variance linear in the predictors), White's special test (variance that follows the mean) and a BART",
                        "permutation test (variance that depends on the predictors in any way, also on one that is not in the mean).",
                        "A small p_value suggests refitting with fit_model heteroskedastic true or, for a positive right-skewed",
                        "response, response_transform log."),
    inputSchema = schema("model_id", model_id_prop, list(
      tests = list(type = "array", items = list(type = "string", enum = list("breusch_pagan", "white", "bart")), description = "Default: all three."),
      num_permutations = list(type = "integer", description = "For the bart test. Default 50; its smallest p-value is 1 / (num_permutations + 1)."),
      seed = list(type = "integer", description = "Default 1.")),
      plot_prop("the plot of the residuals against the fitted values")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, "regression", "check_assumption_homoskedasticity")
      not_of_quantile(fit, "check_assumption_homoskedasticity")
      wanted <- wants_plot(a)
      tests <- if (length(a$tests)) as.character(unlist(a$tests)) else c("breusch_pagan", "white", "bart")
      t <- drawing(wanted, quietly(check_assumption_homoskedasticity(fit, tests = tests, num_permutations = as.integer(a$num_permutations %||% 50L),
                                                                     seed = as.integer(a$seed %||% 1L), plot = wanted)))
      attr(t, "residuals") <- NULL
      with_scale(fit, list(
        tests = t,
        note = paste0("statistic: n R^2 (df degrees of freedom) for breusch_pagan and white, the pseudo-R^2 of the BART model of the squared residuals for bart; ",
                      "after a small p_value try ", noise_advice(fit))))
    }),

  check_assumption_independence = list(
    description = paste("Test whether a regression model's noise is independent across rows (check_assumption_independence), along a structure that only",
                        "the caller knows: an order (time; Ljung-Box, Durbin-Watson), groups (rows sharing something unmeasured, such as a",
                        "person, school, batch or site; an intraclass-correlation permutation test) or coordinates (Moran's I), each also",
                        "with a BART permutation test. If groups reject, refit with fit_model random_intercepts; for an order or",
                        "coordinates, add the time or the coordinates as predictors."),
    inputSchema = schema("model_id", model_id_prop, list(
      order = list(type = c("string", "array"), description = "A column of the training data, or a number per training row (in training order)."),
      groups = list(type = c("string", "array"), description = "A column of the training data, or a label per training row."),
      coordinates = list(type = "array", description = "Names of numeric columns of the training data, or a [x, y, ...] per training row."),
      max_lag = list(type = "integer", description = "Ljung-Box: the largest lag (default min(10, n / 5))."),
      k_neighbors = list(type = "integer", description = "Moran's I: neighbours of each row (default 8)."),
      seed = list(type = "integer", description = "Default 1."))),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, "regression", "check_assumption_independence")
      not_of_quantile(fit, "check_assumption_independence")
      one <- function(v) if (is.null(v)) NULL else if (is.character(v) && length(v) == 1) v else unlist(v)
      coords <- a$coordinates
      if (!is.null(coords)) {
        coords <- if (all(vapply(coords, function(c) is.character(c) && length(c) == 1, TRUE))) as.character(unlist(coords))
                  else do.call(rbind, lapply(coords, function(r) as.numeric(unlist(r))))
      }
      t <- quietly(check_assumption_independence(fit, order = one(a$order), groups = one(a$groups), coordinates = coords,
                                     max_lag = if (is.null(a$max_lag)) NULL else as.integer(a$max_lag),
                                     k_neighbors = as.integer(a$k_neighbors %||% 8L), seed = as.integer(a$seed %||% 1L), plot = FALSE))
      attr(t, "residuals") <- attr(t, "plot") <- NULL
      with_scale(fit, list(tests = t, note = "a small p_value: the noise is not independent along that structure"))
    }),

  check_calibration = list(
    description = paste("Check whether a model's predictions mean what they say, on rows it did not see (check_calibration). Classification,",
                        "multiclass and ordinal: whether an event predicted with probability 0.3 happens 30% of the time. Regression, count and hurdle",
                        "models: whether the prediction intervals of every level contain the share of the responses that they state, and those of 90% also for small and for large predictions. Small p_values in",
                        "tests: not calibrated. Not for quantile, survival and causal models. The first check to make before probabilities or",
                        "intervals are reported."),
    inputSchema = schema("model_id", model_id_prop, held_out_props(),
      list(response = list(type = "string", description = "With data: the column of responses."),
           exposure_column = list(type = "string", description = "With data, count models: the column of exposures (default: 1 each)."),
           censored_column = list(type = "string", description = "With data, censored regression: a column, true (or 1) where the response is right-censored."),
           upper_column = list(type = "string", description = "With data, censored regression: the column of the upper ends of the intervals."),
           k_folds = list(type = "integer", description = "Without data: the number of folds (default 5)."),
           seed = list(type = "integer", description = "Default 1."),
           conf_level = list(type = "number", description = "Level of the intervals, default 0.95.")),
      plot_prop("the plot of observed against predicted")),
    run = function(a) {
      fit <- get_model(a$model_id)
      rows <- checked_rows(fit, a)
      check <- quietly(do.call(check_calibration, c(list(fit), rows, folds_args(a), conf_level = a$conf_level %||% 0.95, plot = FALSE)))
      tests <- plain_table(check)
      if (is.null(attr(check, "bins"))) {
        coverage <- attr(check, "coverage")
        answer <- list(tests = tests, coverage = coverage[coverage$level %in% c(0.5, 0.8, 0.9, 0.95), ],
                       coverage_by_prediction = attr(check, "coverage_by_prediction"), pit_histogram = attr(check, "histogram"), note = CALIBRATED_INTERVALS)
        panels <- 3
      } else {
        answer <- list(tests = tests, bins = attr(check, "bins"), calibration_error = as.list(attr(check, "calibration_error")), note = CALIBRATED_CLASSES)
        panels <- length(unique(tests$level))
      }
      draw_check(a, list(attr(check, "plot")), max(600, 230 * panels))
      answer
    }),

  log_predictive_density = list(
    description = paste("Score a model by the log density (for classes and counts the log probability) that it gives to responses it did not see",
                        "(log_predictive_density); larger is better. For comparing models of the same rows and response that differ in their",
                        "distribution, such as Poisson and negative binomial or constant and heteroskedastic noise, which cross_validate cannot tell",
                        "apart: compare_with gives the difference with its standard error. Not for quantile, survival and causal models."),
    inputSchema = schema("model_id", model_id_prop, list(compare_with = list(type = "string", description = "The model_id of a second model of the same rows and response: also give the difference (this model minus that one).")),
      held_out_props(),
      list(response = list(type = "string", description = "With data: the column of responses."),
           exposure_column = list(type = "string", description = "With data, count models: the column of exposures (default: 1 each)."),
           censored_column = list(type = "string", description = "With data, censored regression: a column, true (or 1) where the response is right-censored."),
           upper_column = list(type = "string", description = "With data, censored regression: the column of the upper ends of the intervals."),
           k_folds = list(type = "integer", description = "Without data: the number of folds (default 5)."),
           seed = list(type = "integer", description = "Default 1."))),
    run = function(a) {
      fits <- lapply(c(a$model_id, a$compare_with), get_model)
      if (length(fits) == 2 && !has_rows(a) && !is.null(fits[[1]]$y) && !is.null(fits[[2]]$y)) same_responses(fits[[1]], fits[[2]])
      found <- lapply(fits, function(fit) quietly(do.call(log_predictive_density, c(list(fit), checked_rows(fit, a), folds_args(a)))))
      answer <- as.list(plain_table(found[[1]]))
      if (length(found) == 2) {
        by_row <- attr(found[[1]], "pointwise") - attr(found[[2]], "pointwise")
        answer <- c(answer, list(compared_with = plain_table(found[[2]]), difference = sum(by_row), difference_se = sqrt(length(by_row)) * stats::sd(by_row)))
      }
      c(answer, list(note = DENSITIES))
    }),

  check_posterior_predictive = list(
    description = paste("Check whether responses simulated from a model look like the observed ones (check_posterior_predictive), by statistics such",
                        "as the variance, the largest value or the share of zeros. A small p_value: the model does not reproduce that statistic, so",
                        "its kind (its noise, its family) does not fit the data. For regression, count and hurdle models fitted in this session, not",
                        "quantile or censored ones."),
    inputSchema = schema("model_id", model_id_prop, list(statistics = list(type = "array", items = list(type = "string", enum = list("mean", "variance", "skewness", "min", "max", "share_zeros")), description = "Default: those that the kind of model does not fit by itself."),
           seed = list(type = "integer", description = "Default 1."),
           conf_level = list(type = "number", description = "Level of the intervals, default 0.95.")),
      plot_prop("the histograms of the simulated statistics with the observed values")),
    run = function(a) {
      fit <- get_model(a$model_id)
      check <- quietly(check_posterior_predictive(fit, statistics = if (length(a$statistics)) as.character(unlist(a$statistics)), conf_level = a$conf_level %||% 0.95,
                                                  seed = as.integer(a$seed %||% 1L), plot = FALSE))
      draw_check(a, list(attr(check, "plot")), max(600, 230 * nrow(check)))
      list(statistics = plain_table(check), note = "mean, lower and upper are of the simulated responses; a small p_value: the observed value is unusual among them")
    }),

  check_survival_predictions = list(
    description = paste("Check the survival curves of a survival model (fit_survival with one type of event) or of a censored regression on subjects",
                        "it did not see (check_survival_predictions): concordance (0.5: no better than chance), the integrated Brier score against",
                        "that of the Kaplan-Meier curve, which knows no predictors (scaled_brier: the share of the error removed), and observed",
                        "against expected events by group of predicted risk."),
    inputSchema = schema("model_id", model_id_prop, held_out_props("Subjects that the model was not fitted to, with their times and events"),
      list(time = list(type = "string", description = "With data: the column of event or censoring times."),
           event = list(type = "string", description = "With data: the event column, 1 (or true) for an event and 0 for censored."),
           times = list(type = "array", items = list(type = "number"), description = "The times at which the predictions are checked, increasing. Default: chosen from the data."),
           num_groups = list(type = "integer", description = "The number of risk groups (default 3)."),
           log_scale = list(type = "boolean", description = "Censored regression: true (default) if the response is the log of the time."),
           k_folds = list(type = "integer", description = "Without data: the number of folds (default 5)."),
           seed = list(type = "integer", description = "Default 1."),
           conf_level = list(type = "number", description = "Level of the intervals, default 0.95.")),
      plot_prop("the Brier score over time and the predicted against the Kaplan-Meier curves")),
    run = function(a) {
      fit <- get_model(a$model_id)
      given <- list()
      if (has_rows(a)) {
        if (is.null(a$time) || is.null(a$event)) stop("time and event: with data, the columns of the times and of the events")
        df <- as_frame(a$data, a$data_csv_path)
        event <- column_of(df, a$event, "event")
        event <- if (is.factor(event)) c(`TRUE` = 1, `FALSE` = 0)[as.character(event)] else event
        given <- list(new_data = new_rows(fit, df), new_time = as.numeric(column_of(df, a$time, "time")), new_event = unname(event))
      } else if (!is.null(a$time) || !is.null(a$event)) stop("time and event are for data")
      if (!is.null(a$times)) given$times <- as.numeric(unlist(a$times))
      check <- quietly(do.call(check_survival_predictions, c(list(fit), given, folds_args(a), num_groups = as.integer(a$num_groups %||% 3L),
                                                             log_scale = a$log_scale %||% TRUE, conf_level = a$conf_level %||% 0.95, plot = FALSE)))
      draw_check(a, check$plot, c(350, max(300, 230 * length(unique(check$curves$group)))))
      list(summary = check$summary, risk_groups = check$risk_groups, brier = check$brier,
           note = paste("a scaled_brier of 0 or less: no better than the Kaplan-Meier curve; observed and expected are numbers of events by group of predicted risk,",
                        "and a small p_value says that they disagree"))
    }),

  check_causal_assumptions = list(
    description = paste("Check what the effects of a causal model (fit_causal) rest on (check_causal_assumptions): overlap of the propensity scores of",
                        "the treated and control units, balance of the covariates before and after weighting (a weighted_difference beyond 0.1",
                        "deserves a look), and sensitivity: how strong an unmeasured confounder would have to be to explain the effect away, with the",
                        "covariates as benchmarks. To make before an effect is reported. Not for loaded models."),
    inputSchema = schema("model_id", model_id_prop, list(estimand = list(type = "string", enum = list("ATE", "ATT", "ATC"), description = "The average effect that the weights are for (default ATE)."),
           k_folds = list(type = "integer", description = "The folds of the models of the propensity score (default 5)."),
           seed = list(type = "integer", description = "Default 1."),
           conf_level = list(type = "number", description = "Level of the intervals; default that of the model.")),
      plot_prop("the plots of overlap, balance and sensitivity")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, "causal", "check_causal_assumptions")
      check <- quietly(do.call(check_causal_assumptions, c(list(fit), folds_args(a), estimand = a$estimand %||% "ATE",
                                                           if (!is.null(a$conf_level)) list(conf_level = a$conf_level), plot = FALSE)))
      draw_check(a, check$plot, c(350, max(350, 100 + 25 * nrow(check$balance)), 350))
      list(overlap = check$overlap, balance = check$balance, sensitivity = check$sensitivity, benchmarks = check$benchmarks,
           note = paste("overlap: effective_n is the number of units after weighting, outside the number with a propensity score beyond the range of the other arm, flagged the number",
                        "that the overlap rule of the fit flags (num_flagged). bias_estimate and bias_interval, in units of the effect: the bias that would move the estimate, or the",
                        "end of its interval, to 0 (0: the interval contains it); compare their sizes with the bias that leaving out each covariate would give (benchmarks:",
                        "difference between the arms and effect on the response, in standard deviations; a positive bias means that the effect would be estimated too large,",
                        "a negative one too small)"))
    }),

  check_systematic_error_regions = list(
    description = paste("Find regions of the predictors in which a model predicts too low or too high on average, at rows it did not see",
                        "(check_systematic_error_regions): the rule of each region, its mean error (response minus prediction) and a p_value that",
                        "allows for the search. Small p_values: something is missing in the model there. For regression, binary classification, count",
                        "and hurdle models, not quantile ones."),
    inputSchema = schema("model_id", model_id_prop, held_out_props(),
      list(response = list(type = "string", description = "With data: the column of responses."),
           exposure_column = list(type = "string", description = "With data, count models: the column of exposures (default: 1 each)."),
           search_in = list(type = "array", items = list(type = "string"), description = "The columns to look for regions in: of the data if they are given, also ones that the model does not have, else predictors. Default: all predictors."),
           max_depth = list(type = "integer", description = "The most splits that make a region (default 2)."),
           k_folds = list(type = "integer", description = "Without data: the number of folds (default 5)."),
           seed = list(type = "integer", description = "Default 1."),
           conf_level = list(type = "number", description = "Level of the intervals, default 0.95.")),
      plot_prop("the mean errors of the regions")),
    run = function(a) {
      fit <- get_model(a$model_id)
      given <- checked_rows(fit, a)
      if (length(a$search_in)) {
        df <- if (has_rows(a)) as_frame(a$data, a$data_csv_path) else fit$X
        wanted <- as.character(unlist(a$search_in))
        unknown <- setdiff(wanted, names(df))
        if (length(unknown)) stop("search_in: no column(s) ", paste(unknown, collapse = ", "))
        given$search_in <- df[, wanted, drop = FALSE]
      }
      check <- quietly(do.call(check_systematic_error_regions, c(list(fit), given, folds_args(a), max_depth = as.integer(a$max_depth %||% 2L),
                                                                 conf_level = a$conf_level %||% 0.95, plot = FALSE)))
      draw_check(a, list(attr(check, "plot")), max(600, 100 + 80 * nrow(check)))
      with_scale(fit, list(regions = plain_table(check), note = "mean_error is response minus prediction: positive where the model predicts too low"))
    }),

  check_extrapolation = list(
    description = paste("Find new rows that are unlike the training data, so that their predictions are extrapolations not to be trusted",
                        "(check_extrapolation): those more dissimilar than training rows are from each other, and those with a predictor outside its",
                        "training range. To make before predict on new data. For models of fit_model fitted in this session."),
    inputSchema = schema("model_id", model_id_prop, data_props,
      plot_prop("the dissimilarity of the new and of the training rows")),
    run = function(a) {
      fit <- get_model(a$model_id)
      df <- as_frame(a$data, a$data_csv_path)
      check <- quietly(check_extrapolation(fit, new_rows(fit, df), plot = FALSE))
      draw_check(a, list(attr(check, "plot")), 600)
      shown <- which(check$flagged %in% TRUE | nzchar(check$outside))
      list(n = nrow(check), num_flagged = sum(check$flagged %in% TRUE), num_outside = sum(nzchar(check$outside)), threshold = attr(check, "threshold"),
           rows = data.frame(row = shown, dissimilarity = check$dissimilarity[shown], flagged = check$flagged[shown], nearest_training_row = check$nearest[shown],
                             outside = check$outside[shown]),
           note = paste("rows has the rows that are flagged (dissimilarity above threshold) or have predictors outside their training range (outside), numbered from 1 like",
                        "the training rows"))
    }),

  convergence_diagnostics = list(
    description = paste("Convergence of the MCMC: R-hat across chains and effective sample sizes. For regression, binary classification and ordinal models fit with",
                        "num_chains >= 2; not for causal, survival, recurrent, hurdle, count and multiclass models."),
    inputSchema = schema("model_id", model_id_prop, plot_prop("the plots of the sampler by iteration (sigma^2 for regression, acceptance rates, number of nodes and depth of the trees)")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, c("regression", "classification", "ordinal"), "convergence_diagnostics")
      if (is.null(fit$num_chains) || fit$num_chains < 2) stop("this model has one chain: refit with num_chains = 4 to check convergence")
      if (wants_plot(a)) drawing(TRUE, quietly(plot_convergence_diagnostics(fit)), 1000, 750)
      d <- quietly(bart_machine_convergence_diagnostics(fit, verbose = FALSE))
      with_scale(fit, list(
        converged = d$converged, max_rhat = d$max_rhat, rhat_threshold = d$rhat_threshold, num_chains = d$num_chains,
        draws_per_chain = d$draws_per_chain, diagnostics = utils::head(d$diagnostics, 20),
        advice = if (is.na(d$converged)) "R-hat not available: each chain needs at least 4 draws after burn-in" else if (d$converged) "converged"
                 else paste0("not converged, which is common for BART: a longer burn-in can predict better or worse",
                             if (!d$censored) "; compare settings by their held-out error (cross_validate where it takes the model, or predict at rows left out of the fit), not by R-hat")))
    }),

  partial_dependence = list(
    description = paste("Partial dependence of the prediction on one predictor: the average prediction at quantiles of that predictor, with a credible band.",
                        "For classification it is on the probit scale, for a model of log(y) (response_transform log) on that of log(y).",
                        "For an ordinal model it is the average probability of every level, and in latent the average latent mean."),
    inputSchema = schema(c("model_id", "predictor"), model_id_prop, list(predictor = list(type = "string")), conf_prop,
                         plot_prop("the partial dependence plot")),
    run = function(a) {
      fit <- get_model(a$model_id)
      need_kind(fit, c("regression", "classification", "ordinal"), "partial_dependence")
      not_of_quantile(fit, "partial_dependence")
      grDevices::pdf(NULL); on.exit(grDevices::dev.off())
      wanted <- wants_plot(a)
      pd <- drawing(wanted, quietly(pd_plot(fit, j = a$predictor, conf_level = a$conf_level %||% 0.95, verbose = wanted)))
      if (is.null(pd)) stop("\"", a$predictor, "\" has the same value at all the quantiles: there is no dependence to show")
      if (kind_of(fit) == "ordinal") {
        num_values <- length(pd$x_j_quants)
        return(list(
          predictor = a$predictor,
          partial_dependence = data.frame(level = rep(fit$y_levels, each = num_values), value = rep(unname(pd$x_j_quants), length(fit$y_levels)),
                                          average_prediction = as.vector(pd$bart_avg_predictions_by_quantile),
                                          lower = as.vector(pd$bart_avg_predictions_lower), upper = as.vector(pd$bart_avg_predictions_upper)),
          latent = data.frame(value = unname(pd$x_j_quants), average_prediction = pd$bart_avg_latent_by_quantile, lower = pd$bart_avg_latent_lower,
                              upper = pd$bart_avg_latent_upper),
          note = ORDINAL_DEPENDENCE))
      }
      out <- list(predictor = a$predictor, partial_dependence = data.frame(value = pd$x_j_quants, average_prediction = pd$bart_avg_predictions_by_quantile,
                  lower = pd$bart_avg_predictions_lower, upper = pd$bart_avg_predictions_upper))
      if (is_log(fit)) out$note <- "the average prediction of log(y): a difference of d between two values multiplies y by exp(d)"
      with_scale(fit, out)
    }),

  cross_validate = list(
    description = "Out-of-sample error by k-fold cross-validation (refits the model k times): RMSE for regression, misclassification for classification, with ordered_levels the ranked probability score of an ordinal model, and with quantile the check loss.",
    inputSchema = schema("response", data_props, list(
      response = list(type = "string"), k_folds = list(type = "integer", description = "Default 5."),
      response_transform = list(type = "string", enum = list("none", "log"), description = paste(
        "Regression: log cross-validates the model of log(y) of fit_model. The errors are those of predictions of y, so they compare with those of",
        "none (the default).")),
      quantile = list(type = "number", description = "Regression: cross-validates the quantile model of fit_model, for this probability. The error is the check loss, which compares only with that of the same quantile."),
      heteroskedastic = list(type = "boolean", description = "Regression: cross-validates the model with heteroskedastic noise of fit_model. The RMSE hardly tells it from others: compare log_density."),
      variance_prior_sd = list(type = "number", description = "With heteroskedastic: as in fit_model (default 1.5)."),
      log_density = list(type = "boolean", description = paste(
        "Regression: also the mean log predictive density of the left-out responses (log_density; larger is better), which judges the",
        "whole predictive distribution, the noise included. The models of the folds then have other seeds.")),
      summarize_posterior_via = list(type = "string", enum = list("mean", "median", "mode"), description = paste(
        "Regression: whether a left-out row is predicted by the mean (default), the median or the mode of its posterior draws; the errors are those of these predictions.",
        "For response_transform log with heteroskedastic take the median.")),
      ordered_levels = list(type = "array", items = list(type = "string"), description = "Cross-validates an ordinal model: the response's levels from lowest to highest (three or more)."),
      ordinal_link = list(type = "string", enum = list("probit", "cloglog"), description = "Ordinal models: the link (default probit)."),
      linear_covariates = list(type = "array", items = list(type = "string"), description = "Ordinal models: numeric predictor columns that get a linear part as well."),
      random_intercepts = list(type = "string", description = "Ordinal models: a text predictor column whose groups get random intercepts."),
      num_trees = list(type = "integer", description = "Default 50."), seed = list(type = "integer", description = "Default 1."))),
    run = function(a) {
      df <- as_frame(a$data, a$data_csv_path)
      y <- column_of(df, a$response, "response")
      if (anyNA(y)) stop("the response has missing values: drop those rows first")
      parts <- list()                                                               # of an ordinal model
      for (opt in c("ordinal_link", "linear_covariates", "random_intercepts")) if (!is.null(a[[opt]])) parts[[opt]] <- as.character(unlist(a[[opt]]))
      if (!is.null(a$ordered_levels)) {
        y <- ordered_response(y, a$ordered_levels)
        if (nlevels(y) < 3) stop("ordered_levels must be three or more different levels; a response of two is a classification without it")
      } else if (length(parts)) {
        stop(paste(names(parts), collapse = ", "), ": cross_validate takes these for an ordinal model only: give ordered_levels, the levels of the response from lowest to highest")
      } else if (is.numeric(y) && all(stats::na.omit(y) %in% c(0, 1))) y <- factor(y)      # as fit_model: 0/1 is classification
      if (is.factor(y) && !is.ordered(y)) {
        y <- droplevels(y)
        if (nlevels(y) > 2) stop("cross_validate supports regression and two classes; for more classes, fit_model with tune true cross-validates the multiclass model")
      }
      of_quantile <- wants_quantile(a, y)
      of_log <- wants_log(a, y)
      noise <- Filter(function(opt) isTRUE(a[[opt]]), c("heteroskedastic", "log_density"))
      if (length(noise) && is.factor(y)) stop(paste(noise, collapse = ", "), ": only for a regression")
      only_regression(a, if (is.ordered(y)) "ordinal" else if (is.factor(y)) "classification" else "regression")
      check_noise_prior(a)
      if (of_quantile && "log_density" %in% noise) stop("quantile does not take log_density: a quantile model is not one of the distribution of the response")
      args <- c(list(df[, setdiff(names(df), a$response), drop = FALSE], y, k_folds = a$k_folds %||% 5L, num_trees = a$num_trees %||% 50L,
                     seed = a$seed %||% 1L, num_chains = 1L, verbose = FALSE), parts, if (of_log) list(response_transform = "log"), if (of_quantile) list(quantile = a$quantile),
                if ("heteroskedastic" %in% noise) c(list(heteroskedastic = TRUE), a["variance_prior_sd"][!is.null(a$variance_prior_sd)]), if ("log_density" %in% noise) list(loss_function = "log_density"),
                 list(summarize_posterior_via = a$summarize_posterior_via %||% "mean"))
      counted <- quietly(counting_unreliable_means(do.call(k_fold_cv, args)))
      cv <- counted$value
      cv$y_hat <- NULL; cv$folds <- NULL; cv$phat <- NULL; cv$pointwise_log_density <- NULL
      if (of_quantile) cv$quantile <- a$quantile
      if (of_log) cv <- c(cv, list(response_transform = "log", scale = "y: the errors of predictions of y, which compare with those of a model of y"))
      if (counted$n > 0) cv$warnings <- I(unreliable_means(counted$n))
      cv
    }),

  save_model = list(
    description = paste("Save a model to a file, to load it later with load_model. The default format, bart, is the engine's model file, which",
                        "bartMachine reads in R, Python, Julia and every other language, and which cannot run code. It keeps the",
                        "class labels of a classification. rds (R only) keeps everything, training data included."),
    inputSchema = schema(c("model_id", "path"), model_id_prop, list(
      path = list(type = "string"),
      format = list(type = "string", enum = list("bart", "rds"), description = "Default bart."))),
    run = function(a) {
      fit <- get_model(a$model_id)
      format <- a$format %||% "bart"
      if (format == "rds") { saveRDS(fit, a$path); return(list(saved = a$path, format = "rds")) }
      out <- list(saved = a$path, format = "bart")
      object <- fit
      if (kind_of(fit) == "causal" && identical(fit$method, "bcf")) {
        object <- fit$bcf
        out$note <- "a causal model of method bcf is saved as its Bayesian causal forest: it loads as a model of kind bcf"
      }
      quietly(bart_machine_save(object, a$path))
      if (kind_of(fit) == "classification" && is.null(fit$additions)) {
        out$class_labels <- I(fit$y_levels)
      }
      out
    }),

  load_model = list(
    description = paste("Load a model saved by save_model, by bart_machine_save in R or by bart_save in any other language of bartMachine.",
                        "A loaded model predicts and summarizes but has no training data. The file has the class labels;",
                        "class_labels is only for files of bartMachine 2.2, which have none. rds files (allow_rds) can run code: load only",
                        "files you trust."),
    inputSchema = schema("path", list(
      path = list(type = "string"),
      class_labels = list(type = "array", items = list(type = "string"), description = "Binary classification, for a file without labels: the two labels, the one whose probability the model predicts first. Labels that contradict the file are an error."),
      allow_rds = list(type = "boolean", description = "Also accept an R RDS file (default false)."))),
    run = function(a) {
      if (!file.exists(a$path)) stop("path: no file at ", a$path)
      magic <- readBin(a$path, "raw", 8)
      if (identical(magic, charToRaw("BARTMOD\n"))) {
        labels <- if (!is.null(a$class_labels)) as.character(unlist(a$class_labels))
        fit <- quietly(bart_machine_load(a$path, y_levels = labels))
        if (isTRUE(fit$y_levels_unknown)) {
          return(c(new_model(fit), list(note = "the file has no class labels, so they are 1 (whose probability is predicted) and 0: give class_labels for others")))
        }
      } else {
        if (!isTRUE(a$allow_rds)) stop("the file is not a bartMachine model file; if it is an RDS file you trust, call again with allow_rds true")
        fit <- readRDS(a$path)
        if (!inherits(fit, c("bartMachine", "bartMachineCausal", "bartMachineBCF", "bartMachineSurvival", "bartMachineHurdle", "bartMachineCount"))) {
          stop("the file does not contain a bartMachine model")
        }
      }
      new_model(fit)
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
  msg <- exactly(msg); msg$params <- exactly(msg$params)
  id <- msg$id
  method <- msg$method
  if (is.null(method)) return(invisible())                      # a response to us: ignore
  if (is.null(id) && startsWith(method, "notifications/")) return(invisible())
  switch(method,
    initialize = reply(id, list(
      protocolVersion = if (is.null(msg$params$protocolVersion)) "2025-06-18" else msg$params$protocolVersion,
      capabilities = list(tools = setNames(list(), character())),
      serverInfo = list(name = "bartmachine", version = SERVER_VERSION),
      instructions = paste("Fit BART models (bartMachine, R) and predict with uncertainty. Start with fit_model (or fit_causal, fit_survival,",
                           "fit_recurrent, fit_hurdle, fit_count), then use its model_id with predict, summarize_model, variable_importance,",
                           "partial_dependence or convergence_diagnostics, and check it with the check_ tools, first check_calibration.",
                           "A call answers when its work is done. Time grows with rows x num_trees x (num_burn_in + num_samples) x num_chains, and",
                           "tune, cross_validate, the permutation tests and most check_ tools refit the model many times: if a client gives up on",
                           "long calls, begin with fewer rows, trees or folds.",
                           "save_model writes a file every language of bartMachine reads. bartMachine",
                           as.character(utils::packageVersion("bartMachine"))))),
    ping = reply(id, setNames(list(), character())),
    `tools/list` = reply(id, list(tools = tool_list())),
    `tools/call` = {
      name <- msg$params$name
      if (!is.character(name) || !isTRUE(name %in% names(TOOLS))) return(fail(id, -32602, paste0("unknown tool: ", name)))
      args <- msg$params$arguments; if (is.null(args)) args <- list()
      drawn_png <<- NULL
      result <- tryCatch(list(ok = TRUE, value = TOOLS[[name]]$run(exactly(args))),
                         error = function(e) list(ok = FALSE, value = conditionMessage(e)))
      text <- if (result$ok) as.character(to_json(result$value)) else paste("Error:", result$value)
      content <- list(list(type = "text", text = text))
      if (result$ok && !is.null(drawn_png)) {
        content[[2]] <- list(type = "image", data = gsub("[\r\n]", "", jsonlite::base64_enc(drawn_png)), mimeType = "image/png")
      }
      reply(id, list(content = content, isError = !result$ok))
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
    if (!is.null(msg[["id"]])) fail(msg[["id"]], -32603, conditionMessage(e))
  })
}
