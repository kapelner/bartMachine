#!/usr/bin/env Rscript
# Part (b): the components of ../../run_study.R that the first study left out, with today's default and with 200 trees and alpha = 0.3, through
# component_driver.R. One unit = one component, one arm, one burn-in, one replicate, in an R process of its own with one thread.
# Usage, through ../run_chunks.sh: components.R <out dir> <repository root> <components, comma-separated> <arm:burn-in,...> <replicates, e.g. 1-20>
args <- commandArgs(trailingOnly = TRUE)
source(file.path(args[2], "calibration", "stationary_prior", "common.R"))
here <- dirname(normalizePath(sub("^--file=", "", grep("^--file=", commandArgs(FALSE), value = TRUE)[1])))
r <- as.integer(strsplit(args[5], "-")[[1]]); units <- list()
for (i in r[1]:r[length(r)]) for (co in strsplit(args[3], ",")[[1]]) for (a in strsplit(strsplit(args[4], ",")[[1]], ":")) {
  if (co == "bench-forestfires-hetero" && i > 1) next  # its replicates are 10 folds, run in one go
  units[[length(units) + 1]] <- list(component = co, arm = a[1], burn_in = a[2], rep = i, id = paste(co, a[1], a[2], sprintf("%03d", i), sep = "__"))
}
Sys.setenv(BARTMACHINE_THREADS = "1", OMP_NUM_THREADS = "1")
run_units(units, function(u) {
  out <- tempfile(fileext = ".csv")
  log <- suppressWarnings(system2("Rscript", c(file.path(here, "component_driver.R"), out, args[2], u$component, u$arm, u$burn_in, u$rep), stdout = TRUE, stderr = TRUE))
  if (!file.exists(out)) stop(paste(utils::tail(log, 4), collapse = " | "))
  cbind(read.csv(out), arm = u$arm, burn_in = u$burn_in)
}, args[1])
