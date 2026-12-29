#!/usr/bin/env Rscript
# What an update costs: time, memory and the size of the model, for bart_machine_update() with a burn-in of 50 (update), bartMachine() from scratch at its defaults (full) and from
# scratch with a burn-in of 50 (short), the cheap alternative to updating.
#
# Usage: R_LIBS=<library> scripts/dev/run_copy.sh <directory> calibration/model_update/cost.R <repeats> [largest n] [parts]
#        parts, separated by commas: <n>_<p>_regression, <n>_<p>_classes, size_<p> and stream_<p>; default all. .github/workflows/model-update-study.yml runs a job for each
#        (from the top of the repository; writes RUN_DIR/time.csv, memory.csv, size.csv and stream.csv, a part per setting: RESUME=<RUN_DIR of a stopped run>)
#
# Set before the run: 7 repeats, the median and the range are reported. One fit at a time with 4 threads for 4 chains, in random order within a setting; the load of the machine is recorded with
# every fit, as other sessions use it too. n = 1,000, 5,000, 20,000 and 100,000 rows in all, p = 10 and 200, Friedman's function, regression, and classification with p = 10 at 1,000 and
# 20,000; the new rows are 1%, 5% and 20% of all. A setting is skipped, and said to be, if less than 4 GB plus 15 copies of X would be free. The defaults otherwise (50 trees, 4 chains, 1,000
# draws; 1,500 for classes).
#   time     elapsed and CPU seconds; engine: the part inside the C++ engine, by a wrapper around the routine that this script puts into the loaded package. The rest is R: the model matrix,
#            the prior of sigma^2 and the object. update_300 is an update with a burn-in of 300, only to split the engine's time into the burn-in and the kept draws
#   memory   the peak resident memory (VmHWM, reset before the fit) of a fit in a fresh R process, and the resident memory before it: the package and the data; for an update the old
#            model, which holds the old rows, and the new rows
#   size     of the model in R (object.size) and as files, and along 60 updates of 25 rows from 500 to 2,000 against a fit from scratch to the same rows; and the memory of the process then
#   stream   500 to 2,000 rows in batches of 25, 100 and 500: updated after every batch, refitted after every batch (from scratch, defaults and short), and one refit at the end
args <- commandArgs(TRUE)
suppressMessages(library(bartMachine)); options(bartMachine.verbose = FALSE)
THREADS <- 4; set_bart_machine_num_cores(THREADS, verbose = FALSE)
status <- function(what) as.numeric(gsub("[^0-9]", "", grep(paste0("^", what, ":"), readLines("/proc/self/status"), value = TRUE))) / 1024  # MB
fit <- function(arm, i) switch(arm, full = bartMachine(i$X, i$y, num_chains = 4, seed = i$seed), short = bartMachine(i$X, i$y, num_burn_in = 50, num_chains = 4, seed = i$seed),
  update = bart_machine_update(i$old, i$X, i$y, num_burn_in = 50, seed = i$seed), update_300 = bart_machine_update(i$old, i$X, i$y, num_burn_in = 300, seed = i$seed))

if (args[1] == "child") {  # one fit in a fresh process: <arm> <inputs.rds>
  i <- readRDS(args[3]); invisible(gc()); before <- status("VmRSS")
  writeLines("5", "/proc/self/clear_refs"); stopifnot(status("VmHWM") < 1.1 * before + 5)  # the high-water mark starts again
  m <- fit(args[2], i); cat("MEMORY", before, status("VmHWM"), "\n"); quit(status = 0)
}

repeats <- as.integer(args[1]); largest <- if (length(args) > 1) as.numeric(args[2]) else 1e5
wanted <- if (length(args) > 2) strsplit(args[3], ",")[[1]] else NULL; skip <- function(part) !is.null(wanted) && !part %in% wanted
dir <- Sys.getenv("RUN_DIR", "."); parts <- file.path(dir, "parts"); dir.create(parts, showWarnings = FALSE)
if (nzchar(Sys.getenv("RESUME"))) file.copy(list.files(file.path(Sys.getenv("RESUME"), "parts"), full.names = TRUE), parts)
script <- normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1]))
save_part <- function(x, table, name) { p <- file.path(parts, paste0(table, "_", name, ".csv")); write.csv(x, paste0(p, "~"), row.names = FALSE); file.rename(paste0(p, "~"), p); cat(format(Sys.time(), "%H:%M:%S"), table, name, "\n") }
has_part <- function(table, name) file.exists(file.path(parts, paste0(table, "_", name, ".csv")))
engine <- 0  # seconds in the engine since it was set to 0
for (routine in c("bart_build_cpp", "bart_update_cpp")) local({
  original <- get(routine, asNamespace("bartMachine")); ns <- asNamespace("bartMachine")
  wrapper <- function(...) { t0 <- proc.time()[["elapsed"]]; on.exit(engine <<- engine + proc.time()[["elapsed"]] - t0); original(...) }
  unlockBinding(routine, ns); assign(routine, wrapper, ns)
})
timed <- function(arm, i) {
  gc(FALSE); engine <<- 0; load <- as.numeric(strsplit(readLines("/proc/loadavg"), " ")[[1]][1]); t <- system.time(m <- fit(arm, i))
  list(m = m, row = data.frame(arm, elapsed = t[["elapsed"]], cpu = t[["user.self"]] + t[["sys.self"]], engine, load))
}
friedman <- function(X) 10 * sin(pi * X[, 1] * X[, 2]) + 20 * (X[, 3] - 0.5)^2 + 10 * X[, 4] + 5 * X[, 5]
make <- function(n, p, classes, seed) {
  set.seed(seed); X <- matrix(runif(n * p), ncol = p); f <- friedman(X)
  list(X = as.data.frame(X), y = if (classes) factor(ifelse(runif(n) < pnorm((f - 14) / 5), "yes", "no"), levels = c("yes", "no")) else f + rnorm(n))
}
some <- function(d, rows, ...) list(X = d$X[rows, , drop = FALSE], y = d$y[rows], ...)
available <- function() as.numeric(gsub("[^0-9]", "", grep("^MemAvailable", readLines("/proc/meminfo"), value = TRUE))) / 1024^2  # GB

settings <- rbind(expand.grid(n = c(1000, 5000, 20000, 100000), p = c(10, 200), classes = FALSE), data.frame(n = c(1000, 20000), p = 10, classes = TRUE))
settings <- settings[settings$n <= largest, ]; settings <- settings[order(settings$n * settings$p), ]; shares <- c(0.01, 0.05, 0.2)
for (k in seq_len(nrow(settings))) {
  s <- settings[k, ]; name <- sprintf("%d_%d_%s", as.integer(s$n), as.integer(s$p), if (s$classes) "classes" else "regression")
  if (skip(name) || (has_part("time", name) && has_part("memory", name))) next
  need <- 4 + 15 * s$n * s$p * 8 / 1024^3
  if (available() < need) { cat("SKIPPED", name, "available", available(), "GB, wanted", need, "\n"); writeLines(paste(name, "skipped: less than", round(need, 1), "GB of memory available"), file.path(dir, paste0("SKIPPED_", name, ".txt"))); next }
  d <- make(s$n, s$p, s$classes, 3700000L + k); new <- function(share) seq_len(s$n) > s$n - round(share * s$n)
  old <- lapply(shares, function(share) { r <- !new(share); bartMachine(d$X[r, ], d$y[r], num_chains = 4, seed = 1) })
  inputs <- function(arm, share, seed) if (arm %in% c("full", "short")) some(d, seq_len(s$n), seed = seed) else some(d, new(share), old = old[[match(share, shares)]], seed = seed)
  cells <- rbind(data.frame(arm = c("full", "short", "update_300"), share = c(NA, NA, 0.05)), data.frame(arm = "update", share = shares)); rows <- list()
  for (r in seq_len(repeats)) for (j in sample(nrow(cells))) rows[[length(rows) + 1]] <- cbind(s, share = cells$share[j], rep = r, timed(cells$arm[j], inputs(cells$arm[j], cells$share[j], r))$row, row.names = NULL)
  save_part(do.call(rbind, rows), "time", name)
  rows <- list(); file <- tempfile(fileext = ".rds")
  for (j in which(cells$arm != "update_300")) for (r in 1:2) {
    saveRDS(inputs(cells$arm[j], cells$share[j], r), file, compress = FALSE)
    line <- grep("^MEMORY", system2("Rscript", c(shQuote(script), "child", cells$arm[j], file), stdout = TRUE), value = TRUE)
    if (length(line) != 1) { cat("FAILED memory", name, cells$arm[j], "\n"); next }
    v <- as.numeric(strsplit(line, " ")[[1]][2:3]); rows[[length(rows) + 1]] <- cbind(s, share = cells$share[j], arm = cells$arm[j], rep = r, before = v[1], peak = v[2], row.names = NULL)
  }
  unlink(file); save_part(do.call(rbind, rows), "memory", name); rm(d, old)
}

sizes <- function(m, what) {
  file <- tempfile(); on.exit(unlink(file)); mb <- function(write) { write; v <- file.size(file) / 1024^2; unlink(file); v }
  parts_of <- vapply(m, function(v) as.numeric(object.size(v)), 0)
  data.frame(what, n = m$n, in_r = as.numeric(object.size(m)) / 1024^2, forest = parts_of[["fit"]] / 1024^2, model_matrix = parts_of[["model_matrix_training_data"]] / 1024^2,
    X = parts_of[["X"]] / 1024^2, rest = sum(parts_of[!names(parts_of) %in% c("fit", "model_matrix_training_data", "X")]) / 1024^2, saveRDS = mb(saveRDS(m, file)),
    export = mb(bart_machine_export(m, file)), export_with_data = mb(bart_machine_export(m, file, include_training_data = TRUE)), engine_file = mb(bart_machine_save(m, file)),
    leaves = mean(tail(m$fit$num_leaves, 100)) / m$num_trees)
}
for (p in c(10, 200)) if (!skip(paste0("size_", p)) && !has_part("size", p)) {
  d <- make(2000, p, FALSE, 3710000L + p); scratch <- function(n) bartMachine(d$X[1:n, ], d$y[1:n], num_chains = 4, seed = n)
  m <- scratch(500); invisible(gc()); rows <- list(cbind(p, sizes(m, "first"), updates = 0, rss = status("VmRSS")))
  for (u in 1:60) {
    m <- bart_machine_update(m, d$X[475 + 25 * u + 1:25, ], d$y[475 + 25 * u + 1:25], num_burn_in = 50, seed = u)
    if (u %in% c(1, 5, 10, 20, 40, 60)) { invisible(gc()); rss <- status("VmRSS"); rows[[length(rows) + 1]] <- cbind(p, sizes(m, "updated"), updates = u, rss)
      rows[[length(rows) + 1]] <- cbind(p, sizes(scratch(m$n), "scratch"), updates = u, rss = NA) }
  }
  save_part(do.call(rbind, rows), "size", p)
}
for (p in c(10, 200)) if (!skip(paste0("stream_", p)) && !has_part("stream", p)) {
  d <- make(2000, p, FALSE, 3720000L + p); rows <- list()
  for (r in seq_len(repeats)) for (batch in sample(c(25, 100, 500))) for (arm in sample(c("update", "full", "short"))) {
    first <- timed("full", some(d, 1:500, seed = r)); m <- first$m; total <- first$row; total$arm <- arm
    for (n in seq(500 + batch, 2000, batch)) {
      x <- if (arm == "update") some(d, n - batch + seq_len(batch), old = m, seed = n) else some(d, 1:n, seed = n)
      t <- timed(arm, x); m <- t$m; for (v in c("elapsed", "cpu", "engine")) total[[v]] <- total[[v]] + t$row[[v]]
    }
    rows[[length(rows) + 1]] <- cbind(p, batch, rep = r, total, last = t$row$elapsed, row.names = NULL)
  }
  save_part(do.call(rbind, rows), "stream", p)
}
for (table in c("time", "memory", "size", "stream")) {
  files <- list.files(parts, paste0("^", table, "_.*csv$"), full.names = TRUE)
  if (length(files)) write.csv(do.call(rbind, lapply(files, read.csv)), file.path(dir, paste0(table, ".csv")), row.names = FALSE)
}
