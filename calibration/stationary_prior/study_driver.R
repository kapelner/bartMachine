#!/usr/bin/env Rscript
# Runs one component of ../run_study.R, which is not edited, with a candidate prior: the bartMachine functions that the study calls are masked in the
# global environment by versions that add the arm's arguments. For the components that confirm.R does not cover: the models built on the fits,
# the additions to the sampler and the multiclass methods. No competitors.
# Usage: study_driver.R <out.csv> <repository root> <component> <arm> <burn-in> <reps>
args_ <- commandArgs(trailingOnly = TRUE)
here_ <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
source(file.path(here_, "common.R"))
arm_ <- ARMS[[args_[4]]]
root_ <- args_[2]
trees_ <- if (is.null(arm_$num_trees)) 50 else arm_$num_trees
Sys.setenv(BART_STUDY_NUM_TREES = trees_, BART_STUDY_BURN_IN = args_[5])
arm_$num_trees <- NULL
for (f_ in c("bartMachine", "bart_machine_causal", "bart_machine_survival", "bart_machine_competing_risks", "bart_machine_recurrent", "bart_machine_hurdle", "bart_machine_bcf"))
  local({
    original <- getExportedValue("bartMachine", f_)
    extra <- arm_[names(arm_) %in% c(names(formals(original)), if (f_ != "bart_machine_bcf") names(arm_))]
    if (f_ == "bart_machine_bcf") extra$num_trees <- if (trees_ == 50) NULL else trees_  # BCF has its own default of 200 + 50 trees
    # bart_machine_survival(), _competing_risks() and _recurrent() have num_time_points before "...", so R matches a given nu = to it (partial matching), which
    # sets the time grid and leaves nu at its default. Passing num_time_points by its full name, as NULL (their default) unless the study gives it, avoids that.
    grid <- "num_time_points" %in% names(formals(original))
    assign(f_, function(...) {
      a <- c(list(...), extra)
      if (grid && !"num_time_points" %in% names(a)) a <- c(a, list(num_time_points = NULL))
      do.call(original, a)
    }, envir = globalenv())
  })
# study_wrappers.R also calls some of them as bartMachine::<name>
`::` <- function(pkg, name) {
  pkg <- as.character(substitute(pkg)); name <- as.character(substitute(name))
  if (pkg == "bartMachine" && exists(name, envir = globalenv(), inherits = FALSE)) get(name, envir = globalenv()) else getExportedValue(pkg, name)
}
commandArgs <- function(trailingOnly = FALSE) {
  a <- c("--component", args_[3], "--reps", args_[6], "--cores", Sys.getenv("BARTMACHINE_THREADS", "4"), "--competitors", "none",
    "--datasets", file.path(root_, "datasets"), "--out", args_[1])
  if (trailingOnly) a else c(paste0("--file=", file.path(root_, "calibration", "run_study.R")), a)
}
source(file.path(root_, "calibration", "run_study.R"))
