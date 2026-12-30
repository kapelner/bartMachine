#!/usr/bin/env Rscript
# ../study_driver.R for a single replicate, without other packages' fits: run_study.R loops over seq_len(reps), so it gets a number of replicates that
# nothing else uses, and seq_len() of that number is the wanted replicate. The seeds are those of the study.
# Usage: component_driver.R <out.csv> <repository root> <component> <arm> <burn-in> <replicate>
a_ <- commandArgs(trailingOnly = TRUE)
MARK_ <- 1000003L; REP_ <- as.integer(a_[6])
seq_len <- function(length.out) if (identical(as.integer(length.out), MARK_)) REP_ else base::seq_len(length.out)
driver_ <- file.path(a_[2], "calibration", "stationary_prior", "study_driver.R")
code_ <- parse(driver_)
commandArgs <- function(trailingOnly = FALSE) if (trailingOnly) c(a_[1:5], MARK_) else paste0("--file=", driver_)
for (e_ in as.list(code_)) {
  if (is.call(e_) && identical(e_[[1]], as.name("<-")) && identical(e_[[2]], as.name("commandArgs"))) {  # the driver's arguments for run_study.R, and no competitor on any replicate
    eval(e_, globalenv()); inner_ <- commandArgs
    commandArgs <- function(trailingOnly = FALSE) c(inner_(trailingOnly), "--competitor-reps", "0")
  } else eval(e_, globalenv())
}
