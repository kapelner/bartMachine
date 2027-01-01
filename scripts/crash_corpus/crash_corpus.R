# The crash corpus: every kind of model on awkward data, generated and real (data.R), with the options varied so that every pair of settings occurs
# (models.R). It finds crashes, hangs, silent missing values and results that change when they must not. It says nothing about accuracy or
# calibration: that is calibration/run_study.R.
#
#   Rscript scripts/crash_corpus/crash_corpus.R [options]      (with the bartMachine under test in R_LIBS)
#     --seed N        the case set (default 1): the same seed gives the same cases, data and fits
#     --datasets A,B  only these data sets; "generated", "real", "large", "cc18" and "genes" are all of a group (default: the first two, or any with --case)
#     --models A,B    only these models
#     --shard I/K     only cases I, I + K, ... of the set
#     --case N[,N]    only these cases of the set, by number, to repeat a failure
#     --cores N       cases at a time (default 2; each uses up to 2 threads)
#     --timeout S     limit of a case in seconds (default 120)
#     --out FILE      the results, one row per step of a case (default crash_corpus.csv)
#     --from A,B      no run: read these results files, write the report of all of them
#     --jobs N        with --from: the number of files there should be; fewer is a failure, as cases are missing
#     --report FILE   the report in Markdown (default: $GITHUB_STEP_SUMMARY, else the console)
#
# A case is a data set, a model and its options. It runs in a process of its own, so a crash of R is one failed case. Its steps:
#   fit        the model is fitted, on two threads
#   predict    predictions of the training rows are finite; those of one row are the same alone and among others (class bartMachine)
#   new_data   rows with their columns in another order, a level that training did not have, numbers far outside and missing values
#   columns    new rows that lack a column are refused, and one column too many changes nothing
#   intervals  credible and prediction intervals are finite and in order (class bartMachine)
#   save       the model read back from its file predicts exactly the same, also odd rows and credible intervals, and is saved as the same bytes again; for one case in
#              FRESH_SESSION_EVERY also in a new session of R
#   export     the same for bart_machine_export() and bart_machine_import() (but for the bytes)
#   print      print() and summary() work
#   doubled    fitted again with every number of X twice as large, and for some models also y: the predictions are exactly the same, or twice as large. Only
#              without the linear regression of s_sq_y = "mse", whose last bits change, and for data that are neither huge nor tiny
#   xy         for one case in CHECKED_EVERY: fitted to one data frame Xy, with the response first: exactly the same (class bartMachine)
#   printing   for another: fitted with verbose, serialize and debug_log on, and the pictures of the trees: exactly the same (class bartMachine)
#   impute     causal forests with impute = FALSE: a refusal if values are missing, else exactly the same
#   classes    the predicted classes of a two-class model are those of its probabilities and prob_rule_class
#   background built with wait = FALSE: exactly the same
#   fn:<name>  three of the functions that analyse a model (functions.R), chosen at random for every case, so that over the cases all meet all kinds of data and models
#   threads    fitted again on one thread, the predictions are exactly the same
#
# Failures: crash, timeout, error (one that R raised, not a message of the package), internal_warning (such as "NaNs produced"), not_finite,
# mismatch, bad_interval, refused_later (the package fitted the model but refuses a later step). A refusal of the data by the fit, an error message that the package wrote for the user, is no failure, except on the data set "plain" with
# default options; the report lists the refusals, whose clarity only a person can judge. If a model refuses its options, not the data (it refuses
# them on "plain" too), the case is repeated with the default options and the refusal is recorded as a conflict.
# Exit status 1 if anything failed.

arguments <- commandArgs(trailingOnly = TRUE)
option <- function(name, default = NULL) {
  at <- match(paste0("--", name), arguments)
  if (is.na(at)) default else arguments[at + 1L]
}
listed <- function(text) if (is.null(text)) NULL else strsplit(text, ",", fixed = TRUE)[[1]]
FAILURES <- c("crash", "timeout", "error", "internal_warning", "not_finite", "mismatch", "bad_interval", "refused_plain", "refused_later")
SEED <- as.integer(option("seed", "1"))
FRESH_SESSION_EVERY <- 10L
CHECKED_EVERY <- 5L
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here, "openml.R"), encoding = "UTF-8")
source(file.path(here, "data.R"), encoding = "UTF-8")
source(file.path(here, "models.R"), encoding = "UTF-8")
source(file.path(here, "functions.R"), encoding = "UTF-8")

# ---- the cases ---------------------------------------------------------------------------------------------------------------------------------

# Every data set with every model. The options of each case are the one of 25 random draws that covers most pairs of settings not covered yet,
# where a setting is the data set, the model or the value of an option; an option differs from its default in about a third of the draws
make_cases <- function(seed) {
  set.seed(seed)
  cases <- expand.grid(model = names(MODELS), dataset = names(DATASETS), stringsAsFactors = FALSE)
  # every setting has a number, and covered says of two of them whether some case has both
  values <- lengths(OPTIONS)
  offsets <- cumsum(c(length(MODELS) + length(DATASETS), values))[seq_along(values)]
  covered <- matrix(FALSE, length(MODELS) + length(DATASETS) + sum(values), length(MODELS) + length(DATASETS) + sum(values))
  two <- utils::combn(length(values) + 2L, 2L)
  draw <- function(refused) ifelse(refused | stats::runif(length(values)) > 0.35, 1L, 1L + floor(stats::runif(length(values)) * values))
  pairs_of <- function(i, picks) {
    s <- c(match(cases$model[i], names(MODELS)), length(MODELS) + match(cases$dataset[i], names(DATASETS)), offsets + picks)
    cbind(s[two[1, ]], s[two[2, ]])
  }
  picks <- vector("list", nrow(cases))
  for (i in sample.int(nrow(cases))) {
    if (cases$dataset[i] == "plain") { # the control: default options, which must work
      picks[[i]] <- stats::setNames(rep(1L, length(OPTIONS)), names(OPTIONS))
      next
    }
    refused <- names(OPTIONS) %in% MODELS[[cases$model[i]]]$no
    draws <- lapply(1:25, function(d) draw(refused))
    pairs <- lapply(draws, function(p) pairs_of(i, p))
    best <- which.max(vapply(pairs, function(p) sum(!covered[p]), 0L))
    picks[[i]] <- stats::setNames(as.integer(draws[[best]]), names(OPTIONS))
    covered[pairs[[best]]] <- TRUE
  }
  cases$picks <- picks
  cases$id <- seq_len(nrow(cases))
  cases
}

options_of <- function(picks) Filter(Negate(is.null), Map(function(values, i) values[[i]], OPTIONS, picks))
text_of <- function(args) paste(names(args), vapply(args, function(a) if (is.function(a)) "<made of the data>" else paste(deparse(a), collapse = ""), ""), sep = " = ", collapse = ", ")

# The arguments that only this kind of model has: each with a value other than its default in about a third of the cases, none where all options are at their defaults
own_arguments <- function(model, seed, picks) {
  if (is.null(model$own) || all(picks == 1L)) return(NULL)
  set.seed(seed + 1L)
  Filter(Negate(is.null), lapply(model$own, function(values) if (stats::runif(1) < 0.35) values[[sample.int(length(values), 1L)]]))
}

# The arguments of a fit. Missing values need use_missing_data, and constraints name the columns
arguments_of <- function(args, X, model, seed) {
  if (anyNA(X, recursive = TRUE) && !isFALSE(model$missing_values)) args$use_missing_data <- TRUE
  if (!is.null(args$interaction_constraints)) args$interaction_constraints <- as.list(seq_along(X))
  if (!is.null(args$cov_prior_vec)) { # a weight for every column of the matrix; not where their number depends on more than X
    columns <- tryCatch(ncol(bartMachine::dummify_data(X)), error = function(e) 0L)
    known <- columns > 0 && is.null(args$factor_orders) && is.null(args$missing_indicators) && is.null(model$linear)
    args$cov_prior_vec <- if (known) 10^(-3 * (seq_len(columns) %% 3))
  }
  out <- SMALL
  out[names(args)] <- args
  c(out, list(seed = seed), if (!isFALSE(model$verbose)) list(verbose = FALSE))
}

# ---- one case, in its own process --------------------------------------------------------------------------------------------------------------

INTERNAL_WARNING <- "NaNs produced|NAs introduced|longer object length|number of items to replace|not a multiple|out-of-range|no non-missing arguments|partial match|the condition has length"
INTERNAL_MESSAGE <- paste0("^object '|^argument \"|could not find function|unused argument|subscript|non-conformable|undefined columns|std::|vector::|basic_string|bad_alloc|bad allocation|",
  "cannot allocate|Eigen|index out of|Index out of|not compatible with requested type|Not compatible|expecting a|internal error|invalid '|missing value where")

# Whether an error is a message that the package wrote for the user: stop(call. = FALSE), stop() in one of its functions, or checkmate's
is_refusal <- function(e) {
  message <- conditionMessage(e)
  if (grepl("^no applicable method for '(tidy|glance|augment|predict)'", message)) return(TRUE)
  if (grepl("^Assertion on ", message)) return(TRUE)
  if (grepl(INTERNAL_MESSAGE, message)) return(FALSE)
  call <- conditionCall(e)
  if (is.null(call) || is.function(call[[1]])) return(TRUE) # a function: fitted with do.call()
  is.name(call[[1]]) && exists(as.character(call[[1]]), envir = asNamespace("bartMachine"), inherits = FALSE)
}

numbers_in <- function(x) {
  if (is.data.frame(x) || (is.list(x) && !is.null(names(x)))) {
    x <- unclass(x)
    # not reached within the follow-up: documented as missing or infinite; and the standard deviation of a single draw
    x <- x[!grepl("median|rmst", names(x)) & !(names(x) == "sd" & vapply(x, function(v) is.numeric(v) && all(is.na(v)), NA))]
  }
  if (is.list(x)) return(unlist(lapply(x, numbers_in), use.names = FALSE))
  if (is.factor(x)) as.numeric(x) else if (is.numeric(x) || is.logical(x)) as.numeric(x) else NULL
}

failure <- function(status, ...) stop(structure(class = c("case_failure", "error", "condition"), list(message = paste0(...), call = NULL, status = status)))
must_be_finite <- function(x, what) {
  v <- numbers_in(x)
  if (length(v) == 0) failure("not_finite", what, ": no numbers")
  bad <- !is.finite(v)
  if (any(bad)) failure("not_finite", what, ": ", sum(bad), " of ", length(v), " values are ", paste(unique(as.character(v[bad])), collapse = ", "))
}
must_be_same <- function(a, b, what) {
  a <- numbers_in(a); b <- numbers_in(b)
  if (length(a) != length(b)) failure("mismatch", what, ": ", length(a), " and ", length(b), " numbers")
  if (!identical(a, b)) failure("mismatch", what, ": the largest difference is ", format(max(abs(a - b), na.rm = TRUE)), ", in ", sum(a != b, na.rm = TRUE), " of ", length(a))
}

# Rows such as nobody wanted in the training data
# complete: the columns that must stay without missing values
odd_rows <- function(X, rows, missing, complete = NULL) {
  new <- X[rows, , drop = FALSE]
  for (j in seq_along(new)) {
    column <- new[[j]]
    if (is.list(column) || length(dim(column)) == 2) next
    if (is.factor(column)) column <- factor(replace(as.character(column), 1, "never seen"), levels = c(levels(column), "never seen"), ordered = is.ordered(column))
    else if (is.character(column)) column[1] <- "never seen"
    else if (is.double(column) && is.null(attributes(column))) column[length(column)] <- 1e6 * (1 + abs(column[length(column)]))
    if (missing && !names(new)[j] %in% complete) column[1 + j %% length(column)] <- NA
    new[[j]] <- column
  }
  new[rev(seq_along(new))]
}

# The ways to keep a model: the file of all languages, which documents that it does not have factor_orders, and for the classes that it takes R's own export
# a causal model of method "bcf" is kept as its forest, which the models bcf and bcf_confounded test
formats_of <- function(m, args) if (!identical(m$method, "bcf")) Filter(Negate(is.null), list(
  file = if (is.null(args$factor_orders)) list(write = bart_machine_save, read = bart_machine_load),
  export = if (inherits(m, c("bartMachine", "bartMachineBCF"))) list(write = bart_machine_export, read = bart_machine_import)))

run_steps <- function(case, picks, note) {
  model <- MODELS[[case$model]]
  seed <- SEED * 10000L + case$id
  set.seed(seed)
  data <- DATASETS[[case$dataset]]()
  X <- data$X
  own <- own_arguments(model, seed, picks)
  with_own <- function(args, X, y) c(args, lapply(own, function(value) if (is.function(value)) value(X, y) else value))
  args <- with_own(arguments_of(options_of(picks), X, model, seed), X, data$y)
  fit <- function() { set.seed(seed); model$fit(X, data$y, args) }
  rows <- unique(round(seq(1, nrow(X), length.out = min(5, nrow(X)))))
  is_bart <- identical(model$kind, "bart")
  chosen_functions <- sample(names(FUNCTIONS), 3)
  m <- all <- NULL
  refit <- function() { # refused options are refused on plain data too
    set.seed(seed)
    plain <- DATASETS$plain()
    e <- tryCatch({ model$fit(plain$X, plain$y, with_own(arguments_of(options_of(picks), plain$X, model, seed), plain$X, plain$y)); NULL }, error = identity)
    !is.null(e) && is_refusal(e)
  }
  step <- function(name, code) {
    note(name, "started")
    warnings <- character()
    start <- proc.time()[[3]]
    status <- tryCatch({
      withCallingHandlers(force(code), warning = function(w) { warnings <<- c(warnings, conditionMessage(w)); invokeRestart("muffleWarning") })
      internal <- grep(INTERNAL_WARNING, warnings, value = TRUE)
      if (length(internal)) list("internal_warning", internal[1]) else if (length(warnings)) list("warning", warnings[1]) else list("ok", "")
    }, case_failure = function(e) list(e$status, conditionMessage(e)),
    error = function(e) {
      call <- conditionCall(e)
      if (is_refusal(e)) list("refused", conditionMessage(e)) else
        list("error", paste0(conditionMessage(e), if (!is.null(call)) paste0("  [in ", substr(paste(deparse(call), collapse = " "), 1, 150), "]")))
    })
    if (status[[1]] == "refused" && name == "fit") {
      default <- all(picks == 1L)
      if (default && case$dataset == "plain") status[[1]] <- "refused_plain" else if (!default && refit()) status[[1]] <- "conflict"
    }
    if (status[[1]] == "refused" && name != "fit" && !startsWith(name, "fn:")) status[[1]] <- "refused_later"
    note(name, status[[1]], status[[2]], proc.time()[[3]] - start)
    status[[1]]
  }
  set_bart_machine_num_cores(2, verbose = FALSE)
  status <- step("fit", m <- fit())
  if (status == "conflict") return(run_steps(case, rep(1L, length(picks)), note))
  if (is.null(m)) return(invisible())
  step("predict", {
    all <- model$predict(m, X, seq_len(nrow(X)))
    must_be_finite(all, "predictions")
    if (is_bart && length(numbers_in(all)) %% nrow(X) == 0) {
      one <- model$predict(m, X[rows[2 - (length(rows) < 2)], , drop = FALSE], NULL)
      row <- matrix(numbers_in(all), nrow(X))[rows[2 - (length(rows) < 2)], ]
      must_be_same(one, row, "a row alone and among all")
    }
  })
  step("new_data", must_be_finite(model$predict(m, odd_rows(X, rows, isTRUE(args$use_missing_data), if (!is.null(model$linear)) model$linear(X)), rows), "predictions of odd rows"))
  step("columns", {
    some <- X[rows, , drop = FALSE]
    more <- some
    more[["one too many"]] <- seq_along(rows)
    must_be_same(model$predict(m, more, rows), model$predict(m, some, rows), "with a column too many and without")
    if (ncol(X) > 1) {
      e <- tryCatch({ model$predict(m, some[-1], rows); NULL }, error = identity)
      if (is.null(e)) failure("mismatch", "rows without the column \"", names(X)[1], "\" were predicted") else if (!is_refusal(e)) stop(e)
    }
  })
  if (is_bart) step("intervals", {
    check <- function(ci, what) {
      must_be_finite(ci, what)
      if (is.matrix(ci) && ncol(ci) == 2 && any(ci[, 1] > ci[, 2])) failure("bad_interval", what, ": the lower end is above the upper one")
    }
    check(calc_credible_intervals(m, X[rows, , drop = FALSE]), "credible intervals")
    if (identical(m$pred_type, "regression") && case$model != "quantile") check(calc_prediction_intervals(m, X[rows, , drop = FALSE]), "prediction intervals")
  })
  if (!is.null(all) && !isFALSE(model$save)) {
    training <- X[rows, , drop = FALSE]
    odd <- odd_rows(X, rows, isTRUE(args$use_missing_data), if (!is.null(model$linear)) model$linear(X))
    if (inherits(m, "bartMachineBCF")) { # what is kept has no models to impute
      training <- bartMachine:::bcf_training_covariates(m)[rows, , drop = FALSE]
      odd <- odd_rows(training, seq_along(rows), FALSE)
    }
    formats <- formats_of(m, args)
    for (name in names(formats)) step(if (name == "file") "save" else "export", {
      format <- formats[[name]]
      file <- tempfile()
      again <- tempfile()
      on.exit(unlink(c(file, again)), add = TRUE)
      format$write(m, file)
      loaded <- format$read(file)
      if (case$model == "recurrent") loaded[c("event_times", "end_time")] <- m[c("event_times", "end_time")]
      must_be_same(model$predict(loaded, training, rows), model$predict(m, training, rows), "predictions of the model and of its file")
      must_be_same(suppressWarnings(model$predict(loaded, odd, rows)), suppressWarnings(model$predict(m, odd, rows)), "predictions of odd rows of the model and of its file")
      if (is_bart) must_be_same(calc_credible_intervals(loaded, training), calc_credible_intervals(m, training), "credible intervals of the model and of its file")
      if (name == "file") { # a loaded model is a whole one
        bart_machine_save(loaded, again)
        if (!identical(readBin(again, "raw", file.size(again)), readBin(file, "raw", file.size(file)))) failure("mismatch", "the loaded model is saved as other bytes")
      }
      if (case$id %% FRESH_SESSION_EVERY == SEED %% FRESH_SESSION_EVERY && case$model != "recurrent") {
        data_file <- tempfile()
        result <- tempfile()
        on.exit(unlink(c(data_file, result)), add = TRUE)
        saveRDS(list(X = training, bcf = inherits(m, "bartMachineBCF"), exposure = case$model == "negative_binomial", scores = given_scores(m, training)), data_file)
        code <- sprintf("suppressMessages(library(bartMachine)); d <- readRDS('%s'); m <- %s('%s'); p <- if (d$bcf) bcf_effects(m, d$X, propensity = d$scores) else if (!is.null(d$scores)) predict(m, d$X, new_propensity = d$scores) else if (d$exposure) predict(m, d$X, exposure = rep(1, nrow(d$X))) else if (inherits(m, 'bartMachine')) predict(m, d$X, verbose = FALSE) else predict(m, d$X); saveRDS(p, '%s')",
          data_file, if (name == "file") "bart_machine_load" else "bart_machine_import", file, result)
        said <- suppressWarnings(system2(file.path(R.home("bin"), "Rscript"), c("-e", shQuote(code)), stdout = TRUE, stderr = TRUE))
        if (!file.exists(result)) failure("mismatch", "a fresh session of R cannot use the file: ", paste(utils::tail(said, 2), collapse = " "))
        must_be_same(readRDS(result), model$predict(m, training, rows), "predictions of the model here and in a fresh session of R")
      }
    })
  }
  step("print", utils::capture.output({ print(m); summary(m) }))
  sizes <- abs(as.numeric(unlist(lapply(X, function(column) if (is.numeric(column)) as.numeric(column)), use.names = FALSE)))
  ordinary <- all(sizes[is.finite(sizes)] < 1e100) && all(sizes[is.finite(sizes) & sizes > 0] > 1e-100) && max(abs(data$y)) < 1e100 && max(abs(data$y)) > 1e-100
  scales <- isTRUE(model$scales)
  if (!is.null(all) && is_bart && ordinary && is.null(args$sig_sq_est) && is.null(model$linear) && !startsWith(case$model, "cv") &&
      (identical(args$s_sq_y, "var") || identical(m$pred_type, "classification") || identical(m$pred_type, "multiclass") || identical(m$pred_type, "ordinal"))) step("doubled", {
    twice <- function(X) { for (j in seq_along(X)) if (is.double(X[[j]]) && is.null(attributes(X[[j]]))) X[[j]] <- 2 * X[[j]]; X }
    set.seed(seed)
    of_twice <- model$fit(twice(X), if (scales) 2 * data$y else data$y, args)
    must_be_same(model$predict(of_twice, twice(X), seq_len(nrow(X))), (if (scales) 2 else 1) * all, "the data twice as large")
  })
  again <- function(change = list()) { now <- args; now[names(change)] <- change; set.seed(seed); model$fit(X, data$y, now) }
  if (!is.null(all) && is_bart && case$id %% CHECKED_EVERY == 0L) step("xy", {
    GIVEN_AS_XY <<- TRUE
    of_Xy <- tryCatch(again(), finally = GIVEN_AS_XY <<- FALSE)
    must_be_same(model$predict(of_Xy, X, seq_len(nrow(X))), all, "fitted to Xy and to X and y")
  })
  if (!is.null(all) && is_bart && case$id %% CHECKED_EVERY == 1L) step("printing", {
    flags <- if (startsWith(case$model, "cv")) list(verbose = TRUE) else list(verbose = TRUE, debug_log = TRUE, serialize = TRUE)
    if (!startsWith(case$model, "cv") && !identical(m$pred_type, "multiclass") && !isTRUE(args$soft_splits) && case$model != "soft_splits") flags$print_tree_illustrations <- TRUE
    folder <- tempfile("pictures")
    dir.create(folder)
    before <- setwd(folder)
    tryCatch(utils::capture.output(loud <- again(flags)), finally = setwd(before))
    must_be_same(model$predict(loud, X, seq_len(nrow(X))), all, "printing and silent")
    if (isTRUE(flags$print_tree_illustrations) && length(list.files(folder, "^BART_sample_")) == 0) failure("mismatch", "no pictures of the trees")
    unlink(folder, recursive = TRUE)
  })
  if (!is.null(all) && startsWith(case$model, "bcf")) step("impute", {
    refusal <- NULL
    plain_fit <- tryCatch(again(list(impute = FALSE)), error = function(e) { if (!is_refusal(e)) stop(e); refusal <<- conditionMessage(e); NULL })
    if (any(vapply(X, function(v) any(bartMachine:::is_missing(v)), NA))) { if (is.null(refusal)) failure("mismatch", "missing values were accepted with impute = FALSE") }
    else if (!is.null(refusal)) failure("mismatch", "impute = FALSE was refused without missing values: ", refusal)
    else must_be_same(model$predict(plain_fit, X, seq_len(nrow(X))), all, "with impute and without, nothing missing")
  })
  if (!is.null(all) && identical(m$pred_type, "classification")) step("classes", {
    classes <- predict(m, X, type = "class", verbose = FALSE)
    by_rule <- ifelse(as.numeric(all) > m$prob_rule_class, m$y_levels[1], m$y_levels[2])
    if (!identical(as.character(classes), as.character(by_rule))) failure("mismatch", sum(as.character(classes) != by_rule), " classes are not those of the probabilities")
  })
  if (!is.null(all) && !startsWith(case$model, "cv")) step("background", {
    build <- { set.seed(seed); model$fit(X, data$y, c(args, list(wait = FALSE))) }
    must_be_same(model$predict(bart_machine_wait(build), X, seq_len(nrow(X))), all, "built in the background")
  })
  if (nrow(X) <= 1000 && ncol(X) <= 100) for (name in chosen_functions) step(paste0("fn:", name), {
    response <- attr(model$fit, "response")
    y <- if (is.null(response)) data$y else response(data$y)
    grDevices::pdf(NULL)
    on.exit(grDevices::dev.off(), add = TRUE)
    utils::capture.output(r <- FUNCTIONS[[name]](m, X, y, rows))
  })
  if (!is.null(all)) step("threads", {
    set_bart_machine_num_cores(1, verbose = FALSE)
    must_be_same(model$predict(fit(), X, seq_len(nrow(X))), all, "one thread and two")
  })
  invisible()
}

# Runs the case in this process, writing every step down before and after it, so that what a crash interrupted is known
run_case <- function(case, file) {
  row <- function(...) cat(jsonlite::toJSON(list(...), auto_unbox = TRUE, digits = NA), "\n", file = file, append = TRUE, sep = "")
  note <- function(step, status, message = "", seconds = NA) {
    row(step = step, status = status, message = substr(gsub("[[:space:]]+", " ", enc2utf8(message)), 1, 400), seconds = seconds)
  }
  tryCatch(run_steps(case, case$picks[[1]], note), error = function(e) note("corpus", "error", paste("the corpus itself failed:", conditionMessage(e)), 0))
  row(step = "done", status = "done")
}

# ---- all cases ---------------------------------------------------------------------------------------------------------------------------------

results_of <- function(case, file, ended) {
  lines <- if (file.exists(file)) readLines(file, encoding = "UTF-8", warn = FALSE) else character()
  steps <- lapply(lines, jsonlite::fromJSON)
  pick <- function(name) vapply(steps, function(s) if (is.null(s[[name]]) || is.na(s[[name]])) "" else as.character(s[[name]]), "")
  d <- data.frame(step = pick("step"), status = pick("status"), message = pick("message"), seconds = suppressWarnings(as.numeric(pick("seconds"))))
  finished <- "done" %in% d$step
  interrupted <- if (!finished) (if (nrow(d)) d$step[nrow(d)] else "start")
  d <- d[!d$status %in% c("started", "done"), ]
  if (!finished) d <- rbind(d, data.frame(step = interrupted, status = ended, message = if (ended == "crash") "the process of R ended" else "over the time limit", seconds = NA))
  cbind(version = as.character(utils::packageVersion("bartMachine")), case = case$id, dataset = case$dataset, model = case$model, options = text_of(c(options_of(case$picks[[1]]),
    own_arguments(MODELS[[case$model]], SEED * 10000L + case$id, case$picks[[1]]))), d)
}

run_all <- function(cases, cores, limit) {
  results <- vector("list", nrow(cases))
  running <- list()
  nxt <- 1L
  folder <- tempfile("cases")
  dir.create(folder)
  while (nxt <= nrow(cases) || length(running)) {
    while (length(running) < cores && nxt <= nrow(cases)) {
      case <- cases[nxt, ]
      file <- file.path(folder, case$id)
      job <- parallel::mcparallel({ run_case(case, file); TRUE }, silent = TRUE, mc.set.seed = FALSE)
      running[[length(running) + 1L]] <- list(at = nxt, job = job, file = file, start = proc.time()[[3]])
      nxt <- nxt + 1L
    }
    Sys.sleep(0.02)
    for (r in rev(seq_along(running))) {
      now <- running[[r]]
      ended <- if (!is.null(suppressWarnings(parallel::mccollect(now$job, wait = FALSE)))) "crash" else if (proc.time()[[3]] - now$start > limit) "timeout"
      if (is.null(ended)) next
      if (ended == "timeout") {
        tools::pskill(now$job$pid, tools::SIGKILL)
        suppressWarnings(parallel::mccollect(now$job))
      }
      results[[now$at]] <- results_of(cases[now$at, ], now$file, ended)
      running[[r]] <- NULL
      bad <- results[[now$at]][results[[now$at]]$status %in% FAILURES, ]
      if (nrow(bad)) message(sprintf("case %d  %s, %s: %s in %s: %s", bad$case[1], bad$dataset[1], bad$model[1], bad$status[1], bad$step[1], bad$message[1]))
    }
  }
  do.call(rbind, results)
}

# ---- the report --------------------------------------------------------------------------------------------------------------------------------

# The same failure of many cases is one line: messages are compared without their numbers
report <- function(results, seed, lost = 0L) {
  key <- function(d) paste(d$status, d$step, gsub("[-+]?[0-9.]+(e[-+]?[0-9]+)?|\"[^\"]*\"", "#", d$message))
  grouped <- function(d) {
    if (nrow(d) == 0) return("None.")
    groups <- split(d, factor(key(d), unique(key(d))))
    groups <- groups[order(-vapply(groups, function(g) length(unique(g$case)), 0L))]
    some <- function(v) { v <- unique(v); paste0(paste(utils::head(v, 6), collapse = ", "), if (length(v) > 6) paste0(" and ", length(v) - 6, " more")) }
    clean <- function(s) gsub("|", "\\|", s, fixed = TRUE)
    c("| Status | Step | Cases | Message (of the first) | Data sets | Models | Case numbers |", "|---|---|---|---|---|---|---|",
      vapply(groups, function(g) sprintf("| %s | %s | %d | %s | %s | %s | %s |", g$status[1], g$step[1], length(unique(g$case)), clean(g$message[1]),
        some(g$dataset), some(g$model), some(g$case)), ""))
  }
  failed <- results[results$status %in% FAILURES, ]
  c("# Crash corpus", "", if (lost > 0) c(sprintf("**INCOMPLETE: %d of the jobs handed in no results, so their cases are missing here.**", lost), ""),
    sprintf("bartMachine %s, seed %s: %d cases (%d data sets, %d kinds of model), %d steps. **%d cases failed.**", results$version[1], seed,
      length(unique(results$case)), length(unique(results$dataset)), length(unique(results$model)), nrow(results), length(unique(failed$case))), "",
    sprintf("To repeat a case: `Rscript scripts/crash_corpus/crash_corpus.R --seed %s --case NUMBER`", seed), "",
    "## Failures", "", grouped(failed), "", "## Refusals of the data", "", "No failures: are the messages clear, and is each refusal necessary?", "",
    grouped(results[results$status == "refused", ]), "", "## Options that a model does not take", "", grouped(results[results$status == "conflict", ]))
}

lost <- 0L
if (!is.null(option("from"))) {
  lost <- max(0L, as.integer(option("jobs", "0")) - length(listed(option("from"))))
  results <- do.call(rbind, lapply(listed(option("from")), utils::read.csv, encoding = "UTF-8"))
} else {
  suppressMessages(library(bartMachine))
  message("bartMachine ", utils::packageVersion("bartMachine"), " in ", dirname(find.package("bartMachine")))
  cases <- make_cases(SEED)
  wanted <- listed(option("datasets"))
  if (is.null(wanted) && is.null(option("case"))) wanted <- c("generated", "real")
  wanted <- c(setdiff(wanted, c("generated", "real", "large", "cc18", "genes")), if ("cc18" %in% wanted) names(CC18), if ("genes" %in% wanted) names(GENES), if ("large" %in% wanted) names(LARGE), if ("generated" %in% wanted) names(GENERATED), if ("real" %in% wanted) names(REAL))
  only <- function(name, among, chosen) {
    if (length(unknown <- setdiff(chosen, among))) stop("unknown ", name, ": ", paste(unknown, collapse = ", "))
    if (length(chosen)) chosen else among
  }
  cases <- cases[cases$dataset %in% only("data sets", names(DATASETS), wanted) & cases$model %in% only("models", names(MODELS), listed(option("models"))), ]
  if (!is.null(option("case"))) cases <- cases[cases$id %in% as.integer(listed(option("case"))), ]
  shard <- as.integer(strsplit(option("shard", "1/1"), "/", fixed = TRUE)[[1]])
  cases <- cases[seq_len(nrow(cases)) %% shard[2] == shard[1] %% shard[2], ]
  if (nrow(cases) == 0) stop("no cases")
  message(nrow(cases), " cases, seed ", SEED)
  results <- run_all(cases, as.integer(option("cores", "2")), as.numeric(option("timeout", "120")))
  utils::write.csv(results, option("out", "crash_corpus.csv"), row.names = FALSE, fileEncoding = "UTF-8")
}
target <- option("report", Sys.getenv("GITHUB_STEP_SUMMARY"))
text <- enc2utf8(report(results, SEED, lost))
if (nzchar(target)) cat(text, file = target, sep = "\n", append = TRUE) else writeLines(text)
failures <- length(unique(results$case[results$status %in% FAILURES]))
message(failures, " of ", length(unique(results$case)), " cases failed")
if (lost > 0) message(lost, " jobs handed in no results")
quit(status = if (failures > 0 || lost > 0) 1L else 0L)
