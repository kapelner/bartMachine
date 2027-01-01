# Several models at once: two to four models, three data frames, and CALLS_AT_ONCE calls in any order, between which the data frames are changed. R keeps the data, the draws and the trees of the last
# prediction (.bartMachine_pred_cache and UnpackedTrees). Each call must give exactly what it gives after the cache was cleared, on a copy of the data frame that shares no memory with it.
# data.table: the data frames, also those of the fit, are data.tables. by_reference: they are changed by set(), which changes a column where it is, so that whoever kept the data frame has the
# new values too
CALLS_AT_ONCE <- 40L
KINDS <- c("regression", "quantile", "heteroskedastic", "nonparametric_errors", "soft_splits", "log_response", "linear_and_groups", "binary", "ordinal", "multiclass", "multiclass_logit", "poisson", "survival", "causal", "bcf")
TOGETHER_DATA <- c("plain", "unused_levels", "types", "missing_everywhere", "matrix_column", "many_levels", "odd_names", "ordered_factor", "named_column", "negative_zero", "duplicated_columns", "one_column", "MASS::cats", "datasets::CO2", "survival::veteran")
copy_of <- function(x) unserialize(serialize(x, NULL))

REQUESTS <- list(
  predict = function(model, m, X, rows) model$predict(m, X, rows),
  predict_and_forget = function(model, m, X, rows) if (inherits(m, "bartMachine")) predict(m, X, verbose = FALSE, keep_in_memory = FALSE) else model$predict(m, X, rows),
  class = function(model, m, X, rows) predict(m, X, type = "class", verbose = FALSE),
  posterior = function(model, m, X, rows) bart_machine_get_posterior(m, X, verbose = FALSE),
  credible = function(model, m, X, rows) calc_credible_intervals(m, X, conf_level = 0.8),
  prediction = function(model, m, X, rows) calc_prediction_intervals(m, X),
  prediction_by_draws = function(model, m, X, rows) calc_prediction_intervals(m, X, num_draws_per_row = 7),
  sd = function(model, m, X, rows) bart_machine_get_sd_posterior(m, X),
  nodes = function(model, m, X, rows) node_prediction_training_data_indices(m, X),
  weights = function(model, m, X, rows) get_projection_weights(m, X),
  convergence = function(model, m, X, rows) bart_machine_convergence_diagnostics(m, verbose = FALSE)$diagnostics,
  extrapolation = function(model, m, X, rows) check_extrapolation(m, X, plot = FALSE))

# Changes a data frame: one cell, two rows, the order of the columns, the names of two levels, or nothing but a copy
change <- function(d, by_reference) {
  j <- sample(length(d), 1)
  i <- sample(nrow(d), 2)
  column <- d[[j]]
  simple <- is.null(dim(column)) && !is.list(column)
  kind <- sample(c("cell", "rows", "columns", "levels", "copy"), 1, prob = c(4, 2, 1, 1, 1))
  if (by_reference) { # only what set() does to memory that others may see
    if (simple) data.table::set(d, i = i[1], j = j, value = column[i[2]])
    return(d)
  }
  if (kind == "cell" && simple) d[[j]][i[1]] <- column[i[2]]
  if (kind == "rows") { order <- replace(seq_len(nrow(d)), i, rev(i)); d <- if (data.table::is.data.table(d)) d[order, ] else d[order, , drop = FALSE] }
  if (kind == "columns") d <- if (data.table::is.data.table(d)) d[, rev(seq_along(d)), with = FALSE] else d[rev(seq_along(d))]
  if (kind == "levels" && is.factor(column) && nlevels(column) > 1) { l <- levels(column); l[1:2] <- l[2:1]; levels(d[[j]]) <- l }
  if (kind == "copy") d <- copy_of(d)
  d
}

SUITES$together <- list(
  cases = function(seed) {
    set.seed(seed)
    n <- 20 * length(TOGETHER_DATA)
    data.frame(id = seq_len(n), dataset = rep(TOGETHER_DATA, 20), model = replicate(n, paste(sample(KINDS, sample(2:3, 1)), collapse = "+")), options = rep(c("", "data.table", "by_reference"), each = length(TOGETHER_DATA), length.out = n))
  },
  run = function(case, note) {
    seed <- SEED * 10000L + case$id
    by_reference <- case$options == "by_reference"
    tables <- nzchar(case$options)
    set.seed(seed)
    data <- DATASETS[[case$dataset]]()
    set_bart_machine_num_cores(2, verbose = FALSE)
    step <- stepper(note)
    kinds <- strsplit(case$model, "+", fixed = TRUE)[[1]]
    X <- if (tables) data.table::as.data.table(data$X) else data$X
    frame <- function(rows) if (tables) X[rows, ] else X[rows, , drop = FALSE]
    models <- list()
    of_kind <- list()
    add <- function(m, kind) if (!is.null(m)) { models[[length(models) + 1L]] <<- m; of_kind[[length(models)]] <<- MODELS[[kind]] }
    step("fit", for (kind in kinds) add(tryCatch(MODELS[[kind]]$fit(X, data$y, arguments_of(list(), X, MODELS[[kind]], seed)), error = function(e) if (!is_refusal(e)) stop(e)), kind))
    if (length(models) && !isFALSE(of_kind[[1]]$save)) { # the first again: a copy, which has its identifier, and from its file
      if (stats::runif(1) < 0.5) add(copy_of(models[[1]]), kinds[1])
      step("load", { file <- tempfile(); bart_machine_save(models[[1]], file); add(bart_machine_load(file), kinds[1]) })
    }
    if (!length(models)) return(invisible())
    few <- sample(nrow(X), min(12, nrow(X)))
    frames <- list(frame(seq_len(nrow(X))), frame(few), frame(few)) # the training data, and the same rows twice
    if (by_reference && stats::runif(1) < 0.5) frames[[1]] <- X # the very data of the fit
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    unclear <- NULL
    answer <- function(call, X) {
      set.seed(1)
      tryCatch(suppressWarnings(REQUESTS[[call$what]](of_kind[[call$model]], models[[call$model]], X, seq_len(nrow(X)))), error = function(e) {
        if (!is_refusal(e)) unclear <<- e
        conditionMessage(e)
      })
    }
    calls <- list()
    step("calls", for (i in seq_len(CALLS_AT_ONCE)) {
      f <- sample(3, 1)
      if (i > 1 && stats::runif(1) < 0.4) frames[[f]] <- change(frames[[f]], by_reference)
      call <- list(model = sample(length(models), 1), what = sample(names(REQUESTS), 1, prob = c(6, rep(1, length(REQUESTS) - 1))), frame = f)
      call$X <- as.data.frame(copy_of(frames[[f]]))
      rng <- .Random.seed
      call$answer <- copy_of(answer(call, frames[[f]]))
      assign(".Random.seed", rng, globalenv())
      calls[[i]] <- call
    })
    step("afresh", for (i in seq_along(calls)) {
      call <- calls[[i]]
      bartMachine:::clear_prediction_cache()
      fresh <- answer(call, call$X)
      same <- if (is.character(fresh)) identical(fresh, call$answer) else identical(numbers_in(fresh), numbers_in(call$answer))
      if (!same) failure("mismatch", call$what, " of model ", call$model, " (", class(models[[call$model]])[1], ") on data frame ", call$frame, ", call ", i, ": not what it is afresh: ",
        if (is.character(fresh)) fresh else { a <- numbers_in(fresh); b <- numbers_in(call$answer); if (length(a) == length(b)) paste("differences up to", format(max(abs(a - b), na.rm = TRUE))) else "another number of values" })
    })
    step("errors", if (!is.null(unclear)) stop(unclear))
  })
