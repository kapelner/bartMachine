#!/usr/bin/env Rscript
# Runs the examples of the vignette (the CodeInput blocks of R/vignettes/bartMachine.Rnw) in order, in one session, and
# writes what they print next to what the vignette shows, for updating it after a change of the sampler or its random numbers.
#
#   Rscript scripts/vignette/run_examples.R <output file> [library]
#
# The vignette shortens some outputs, so it is not edited here. Skipped: q("no"), the examples with files of old versions and the installation of an old version.
a <- commandArgs(trailingOnly = TRUE)
if (length(a) > 1) .libPaths(c(a[2], .libPaths()))
root <- normalizePath(file.path(dirname(sub("^--file=", "", grep("^--file=", commandArgs(), value = TRUE)[1])), "..", ".."))
lines <- readLines(file.path(root, "R", "vignettes", "bartMachine.Rnw"))
out <- file(a[1], "w")
setwd(tempfile("examples") |> (\(d) { dir.create(d); d })())
grDevices::pdf(NULL)
options(width = 75)
starts <- grep("\\begin{CodeInput}", lines, fixed = TRUE)
ends <- grep("\\end{CodeInput}", lines, fixed = TRUE)
# the examples run in an environment of their own, so that their variables (b, time, ...) cannot change the runner's
env <- new.env(parent = globalenv())
# data() loads into the global environment by default, where the examples would not see it behind a variable of the same name of
# their own (e.g. automobile after na.omit): load into theirs
env$data <- function(..., envir = env) utils::data(..., envir = envir)
# SKIP (environment): a regular expression of examples not to run, e.g. "rmse_by_num_trees" (an hour; its output is not shown)
skip <- Sys.getenv("SKIP")
source(file.path(root, "scripts", "vignette", "patch_bartman.R"))
for (b in seq_along(starts)) {
  code <- lines[seq(starts[b] + 1, ends[b] - 1)]
  if (any(grepl("old_model|portable\\.rds|install_github", code))) next
  if (nzchar(skip) && any(grepl(skip, code))) next
  if (!grepl("^R> ", code[1])) next  # code of another language (Python, Ruby, ...)
  code <- sub("^(R> |\\+)", "", code)
  code <- code[!grepl('^q\\("no"\\)', code)]
  shown <- character()
  if (grepl("begin{CodeOutput}", lines[ends[b] + 1], fixed = TRUE)) {
    stop_at <- ends[b] + grep("\\end{CodeOutput}", lines[-seq_len(ends[b])], fixed = TRUE)[1]
    shown <- lines[seq(ends[b] + 2, stop_at - 1)]
  }
  time <- system.time(printed <- utils::capture.output({
    for (e in parse(text = code)) {
      r <- tryCatch(withVisible(eval(e, env)), error = function(e) { cat("ERROR:", conditionMessage(e), "\n"); NULL })
      if (!is.null(r) && r$visible) print(r$value)
    }
  }))[["elapsed"]]
  printed <- printed[!grepl("^Iteration [0-9]+/|^bartMachine (vars|factors|before|after|sigsq|CV try)", printed)]
  # the other languages' summaries do not have this line yet (ROADMAP.md, "Convergence: what a build shows"), and their vignettes are checked
  # against this file line by line: take this out when they have it
  printed <- printed[!grepl("^sampling error of the mean prediction:", printed)]
  writeLines(c(sprintf("##### line %d (%.1f s)%s", starts[b], time, if (identical(trimws(shown), trimws(printed))) " same" else ""), code,
    "----- vignette", shown, "----- now", if (length(printed) > 300) c(printed[1:150], "...", utils::tail(printed, 150)) else printed), out)
  flush(out)
}
