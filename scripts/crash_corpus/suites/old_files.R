# Model files of older versions: models that a released version fitted to the awkward data and wrote must predict here what that version predicted. First, with the old version in R_LIBS:
#   Rscript scripts/crash_corpus/suites/old_files.R FOLDER [SEED]
# then with this version: crash_corpus.R --suite old_files --old FOLDER. A case is a data set and a model; its steps are the kinds of files: file (bart_machine_save), export (bart_machine_export) and
# rds (saveRDS of the model, read and, if it asks for that, given to bart_machine_upgrade). Left out is what NEWS.md says was
# wrong until 2.4.0 (corrected()).
OLD_MODELS <- c("regression", "log_response", "quantile", "heteroskedastic", "nonparametric_errors", "censored", "linear_and_groups", "binary", "ordinal", "ordinal_cloglog", "multiclass", "multiclass_probit", "multiclass_logit",
  "multiclass_sequential", "poisson", "negative_binomial", "hurdle", "survival", "competing_risks", "recurrent", "causal", "causal_binary", "bcf")
# Why the version predicted new data wrongly, NULL if it did not: R/NEWS.md, Corrections. wrapper: of a model made of bartMachine()'s, such as a survival model
corrected <- function(new, trained, version, wrapper) {
  missing <- function(is_kind) any(vapply(new, function(v) is_kind(v) && anyNA(v), NA))
  levels <- lapply(trained, function(v) if (is.factor(v) || is.character(v)) unique(as.character(v)))
  dummies <- unlist(Map(function(name, l) if (length(l)) paste0(name, "_", c(l, "order_1")), names(trained), levels))
  if (version < "2.3.0" && missing(is.factor)) "missing values of a factor" else if (missing(is.character)) "missing values of a text column" else
    if (anyDuplicated(c(names(trained), dummies))) "columns that share a name" else
      if (wrapper && "propensity" %in% names(trained)) "a covariate with the name of a column of the model" else if (wrapper && any(vapply(names(new), function(n) length(levels[[n]]) > 0 && !all(as.character(new[[n]]) %in% c(levels[[n]], NA)), NA))) "a level that training did not have"
}

if (!exists("SUITES")) { # the old version writes
  arguments <- commandArgs(trailingOnly = TRUE)
  folder <- normalizePath(arguments[1], mustWork = FALSE)
  dir.create(folder, showWarnings = FALSE, recursive = TRUE)
  invisible(Sys.setlocale("LC_COLLATE", "C"))
  corpus <- dirname(dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))))
  for (f in c("data.R", "models.R")) source(file.path(corpus, f), encoding = "UTF-8")
  options(java.parameters = c("-Xmx3g", "--add-modules=jdk.incubator.vector"))
  suppressMessages(library(bartMachine))
  version <- as.character(utils::packageVersion("bartMachine"))
  java <- version < "2"
  for (e in parse(file.path(corpus, "crash_corpus.R"), keep.source = FALSE)) # odd_rows() and the small arguments of a fit
    if (is.call(e) && identical(e[[1]], as.name("<-")) && as.character(e[[2]])[1] %in% c("odd_rows", "arguments_of", "numbers_in")) eval(e)
  cases <- expand.grid(model = if (java) c("regression", "binary") else OLD_MODELS, dataset = names(DATASETS), stringsAsFactors = FALSE)
  cases <- cases[!cases$dataset %in% c("empty_name", "missing_name"), ] # columns without a name are refused now
  if (java) cases <- cases[!cases$dataset %in% c("list_column", "complex_column", "raw_column", "time_as_list"), ] # columns that were taken by mistake and are refused now
  seed <- if (length(arguments) > 1) as.integer(arguments[2]) else 1L
  set_bart_machine_num_cores(if (java) 1 else 2)
  grDevices::pdf(NULL)
  cases$version <- version
  cases$written <- ""
  for (i in seq_len(nrow(cases))) {
    model <- MODELS[[cases$model[i]]]
    set.seed(seed * 10000L + i)
    data <- DATASETS[[cases$dataset[i]]]()
    if (nrow(data$X) > 1000 || ncol(data$X) > 300) next
    cases$written[i] <- tryCatch({
      args <- arguments_of(list(missing_indicators = if (i %% 2 && !identical(model$missing_values, FALSE)) TRUE), data$X, model, seed * 10000L + i)
      args <- Filter(Negate(is.null), args)
      if (java) names(args) <- sub("^num_samples$", "num_iterations_after_burn_in", sub("^missing_indicators$", "use_missing_data_dummies_as_covars", names(args)))
      if (java) args$serialize <- TRUE
      m <- suppressWarnings(model$fit(data$X, data$y, args))
      rows <- unique(round(seq(1, nrow(data$X), length.out = min(5, nrow(data$X)))))
      new <- list(training = data$X[rows, , drop = FALSE], odd = odd_rows(data$X, rows, isTRUE(args$use_missing_data), if (!is.null(model$linear)) model$linear(data$X)))
      predictions <- lapply(new, function(X) tryCatch(suppressWarnings(model$predict(m, X, rows)), error = conditionMessage))
      base <- file.path(folder, i)
      write <- function(kind, code) tryCatch({ force(code); "" }, error = function(e) paste0(kind, ": ", conditionMessage(e), "; "))
      said <- paste0(if (!java) write("file", bart_machine_save(m, paste0(base, ".bart"))),
        if (inherits(m, c("bartMachine", "bartMachineBCF"))) write("export", suppressWarnings(bart_machine_export(m, paste0(base, ".export")))), if (!java) write("rds", saveRDS(m, paste0(base, ".rds"))))
      # a file with which the old version itself does not predict the same is none of this version's affair
      if (!java && cases$model[i] != "recurrent") for (kind in c("bart", "export")) if (file.exists(paste0(base, ".", kind))) {
        read <- if (kind == "bart") bart_machine_load else bart_machine_import
        again <- tryCatch(suppressWarnings(model$predict(read(paste0(base, ".", kind)), new$training, rows)), error = function(e) NULL)
        if (!identical(numbers_in(again), numbers_in(predictions$training))) {
          unlink(paste0(base, ".", kind))
          said <- paste0(said, kind, ": not even read by the version that wrote it; ")
        }
      }
      saveRDS(list(new = new, predictions = predictions, rows = rows, more = m[c("event_times", "end_time")], X = data$X), paste0(base, ".expected"))
      if (nzchar(said)) said else "ok"
    }, error = function(e) paste("refused:", conditionMessage(e)))
  }
  saveRDS(cases, file.path(folder, "cases.rds"))
  cat(version, "wrote", sum(!startsWith(cases$written, "refused") & nzchar(cases$written)), "models and refused", sum(startsWith(cases$written, "refused")), "\n")
  print(utils::head(sort(table(cases$written), decreasing = TRUE), 15))
  quit(status = 0L)
}

OLD <- normalizePath(option("old", "old_files"), mustWork = FALSE)
SUITES$old_files <- list(
  cases = function(seed) {
    cases <- readRDS(file.path(OLD, "cases.rds"))
    cases$id <- seq_len(nrow(cases))
    cases$options <- paste("written by", cases$version)
    cases[file.exists(file.path(OLD, paste0(cases$id, ".expected"))), ]
  },
  run = function(case, note) {
    model <- MODELS[[case$model]]
    old <- readRDS(file.path(OLD, paste0(case$id, ".expected")))
    step <- stepper(note, function(name) "refused_later")
    readers <- list(bart = bart_machine_load, export = bart_machine_import, rds = function(file) {
      m <- readRDS(file)
      tryCatch({ model$predict(m, old$new$training, old$rows); m }, error = function(e) if (grepl("bart_machine_upgrade", conditionMessage(e))) bart_machine_upgrade(m) else stop(e))
    })
    for (kind in names(readers)) if (file.exists(file <- file.path(OLD, paste0(case$id, ".", kind)))) {
      m <- NULL
      step(paste0(kind, ":read"), m <- readers[[kind]](file))
      if (is.null(m)) next
      if (case$model == "recurrent") m[names(old$more)] <- old$more
      for (what in names(old$new)) step(paste0(kind, ":", what), {
        before <- old$predictions[[what]]
        if (!is.null(why <- corrected(old$new[[what]], old$X, case$version, !identical(model$kind, "bart")))) warning("not compared, as corrected: ", why) else if (!is.character(before)) {
          now <- model$predict(m, old$new[[what]], old$rows)
          if (startsWith(case$version, "1.")) { # its means are sums in another order
            if (!isTRUE(all.equal(numbers_in(now), numbers_in(before), tolerance = 1e-9))) failure("mismatch", "version ", case$version, " predicted something else: ", all.equal(numbers_in(now), numbers_in(before)))
          } else must_be_same(now, before, paste("the predictions of", case$version, "and of this version"))
        }
      })
    }
  })
